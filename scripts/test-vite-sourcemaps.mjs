import assert from 'node:assert/strict';
import { mkdtemp, mkdir, rm, writeFile } from 'node:fs/promises';
import { createServer as createHttpServer } from 'node:http';
import { once } from 'node:events';
import os from 'node:os';
import path from 'node:path';
import test from 'node:test';
import { createServer } from 'vite';
import sourcePlugin from '../apps/ts-tool/vite.mjs';
import packagedPlugin from '../installers-elm-dev/npm/ts-tool/vite.mjs';

const compiledJs = 'this.Elm = { Main: { init() { return "compiled-fixture"; } } };\n';

for (const [owner, elmDevPlugin] of [['source', sourcePlugin], ['npm', packagedPlugin]]) {
    for (const useDevServer of [false, true]) {
        test(`${owner}: dev Elm responses have no fallback map (${useDevServer ? 'daemon/debug' : 'CLI/optimize'})`,
            { skip: process.platform === 'win32' && 'Fake executable fixture requires POSIX', timeout: 15000 },
            async (t) => {
                const root = await mkdtemp(path.join(os.tmpdir(), 'elm-dev-vite-sourcemaps-'));
                const originalPath = process.env.PATH;
                let vite;
                let daemon;
                t.after(async () => {
                    process.env.PATH = originalPath;
                    try {
                        if (vite) await vite.close();
                    } finally {
                        try {
                            if (daemon) await new Promise((resolve, reject) => {
                                daemon.close((error) => error ? reject(error) : resolve());
                                daemon.closeAllConnections();
                            });
                        } finally {
                            await rm(root, { recursive: true, force: true });
                        }
                    }
                });

                await mkdir(path.join(root, 'bin'));
                await writeFile(path.join(root, 'elm.json'), JSON.stringify({ 'source-directories': ['.'] }));
                await writeFile(path.join(root, 'Main.elm'), 'module Main exposing (main)\n');
                await writeFile(path.join(root, 'ordinary.js'), 'export const ordinary = "untouched";\n');

                const requests = [];
                let discovery = null;
                if (useDevServer) {
                    daemon = createHttpServer((request, response) => {
                        const url = new URL(request.url, 'http://localhost');
                        requests.push(url);
                        if (url.pathname !== '/dev/js') {
                            response.writeHead(404).end();
                            return;
                        }
                        response.writeHead(200, { 'Content-Type': 'text/javascript' }).end(compiledJs);
                    });
                    daemon.listen(0, '127.0.0.1');
                    await once(daemon, 'listening');
                    const address = daemon.address();
                    assert.ok(address && typeof address !== 'string');
                    discovery = { http: { domain: '127.0.0.1', port: address.port } };
                }

                // Exercise the real spawn/discovery boundary without an Elm binary or network dependency.
                await writeFile(path.join(root, 'bin', 'elm-dev'), `#!${process.execPath}
import assert from 'node:assert/strict';
const args = process.argv.slice(2);
if (args[0] === 'dev') {
    assert.deepEqual(args, ['dev', 'start']);
    process.stdout.write(${JSON.stringify(JSON.stringify(discovery))});
} else {
    assert.equal(args[0], 'make');
    assert.ok(args.includes('--output=stdout'));
    assert.ok(args.includes('--optimize'));
    process.stdout.write(${JSON.stringify(compiledJs)});
}
`, { mode: 0o755 });
                await writeFile(path.join(root, 'package.json'), '{"type":"module"}');
                process.env.PATH = `${path.join(root, 'bin')}${path.delimiter}${originalPath || ''}`;

                const plugin = elmDevPlugin({
                    useDevServer,
                    mode: useDevServer ? 'debug' : 'optimize',
                    advancedDebugger: useDevServer,
                });
                assert.equal(await plugin.load(path.join(root, 'ordinary.js')), null);
                assert.equal(await plugin.transform('', path.join(root, 'ordinary.js')), null);
                vite = await createServer({
                    root,
                    configFile: false,
                    logLevel: 'silent',
                    plugins: [plugin],
                    optimizeDeps: { noDiscovery: true, include: [] },
                    server: { host: '127.0.0.1', port: 0 },
                });
                await vite.listen();
                const origin = vite.resolvedUrls.local[0];

                for (let attempt = 0; attempt < 2; attempt++) {
                    const response = await fetch(new URL('/Main.elm?import', origin));
                    const body = await response.text();
                    assert.equal(response.status, 200, body);
                    assert.match(body, /compiled-fixture/);
                    assert.doesNotMatch(body, /new Function|eval\(|__elmCode/);
                    assert.ok(body.includes(compiledJs), 'Compiled program must be embedded verbatim');
                    assert.match(body, /\}\)\.call\(__elmScope\)/);
                    assert.match(body, /window\.Elm\.hot\.reload\(__elmScope\)/);
                    assert.match(body, /import\.meta\.hot\.accept/);
                    assert.match(body, /export default/);
                    assert.doesNotMatch(body, /sourceMappingURL/);
                }

                // The load hook must also keep its explicit sentinel on plugin cache hits.
                let requestCount;
                for (let attempt = 0; attempt < 2; attempt++) {
                    const loaded = await plugin.load(path.join(root, 'Main.elm'));
                    assert.equal(typeof loaded, 'object');
                    assert.deepEqual(loaded.map, { mappings: '' });
                    assert.match(loaded.code, /compiled-fixture/);
                    if (attempt === 0) requestCount = requests.length;
                    else assert.equal(requests.length, requestCount, 'Cached loads must not recompile');
                }

                const ordinary = await fetch(new URL('/ordinary.js?import', origin));
                assert.equal(ordinary.status, 200);
                const ordinaryBody = await ordinary.text();
                assert.equal(ordinaryBody, 'export const ordinary = "untouched";\n');

                if (useDevServer) {
                    assert.ok(requests.length > 0);
                    assert.equal(requests[0].searchParams.get('mode'), 'debug');
                    assert.equal(requests[0].searchParams.get('debugger'), 'elm-dev');
                }
            });
    }
}
