import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { mkdtemp, mkdir, readFile, realpath, rm, symlink, writeFile } from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { promisify } from 'node:util';
import test from 'node:test';
import { chromium } from 'playwright';
import { createServer } from 'vite';
import elmDevPlugin from '../../ts-tool/vite.mjs';

const exec = promisify(execFile);
const observe = `
(window.scopes ||= []).push(__elmScope);
(window.exports ||= []).push(__elmExport);
`;
const elmJson = {
    type: 'application',
    'source-directories': ['src'],
    'elm-version': '0.19.1',
    dependencies: {
        direct: { 'elm/browser': '1.0.2', 'elm/core': '1.0.5', 'elm/html': '1.0.0', 'elm/json': '1.1.3' },
        indirect: { 'elm/time': '1.0.0', 'elm/url': '1.0.0', 'elm/virtual-dom': '1.0.3' },
    },
    'test-dependencies': { direct: {}, indirect: {} },
};

function source(revision) {
    return `port module Main exposing (main)
import Browser
import Html exposing (button, div, text)
import Html.Attributes exposing (id)
import Html.Events exposing (onClick)
port outgoing : String -> Cmd msg
type Msg = Increment
main : Program () Int Msg
main =
    Browser.element
        { init = \\_ -> ( 0, outgoing "init" )
        , subscriptions = \\_ -> Sub.none
        , update = \\Increment n -> ( n + ${revision}, outgoing (String.fromInt (n + ${revision})) )
        , view = \\n -> div []
            [ button [ id "elm-button", onClick Increment ] [ text "increment" ]
            , div [ id "value" ] [ text ("revision-${revision}:" ++ String.fromInt n ++ ":雪 \\"quoted\\" \\\\ path") ]
            ]
        }
`;
}

// Real compiler + real daemon (when requested), never fake compiler fixtures.
// Requires elm-dev on PATH and Playwright Chromium installed in this app.
for (const useDevServer of [false, true]) {
    for (const variant of ['dev', 'debug', 'advanced']) {
        test(`direct development wrapper: ${useDevServer ? 'daemon' : 'CLI'}/${variant}`,
            { timeout: 180000 }, async (t) => {
                const root = await realpath(await mkdtemp(path.join(os.tmpdir(), 'elm-vite-wrapper-')));
                let vite;
                let browser;
                const originalHome = process.env.ELM_DEV_HOME;
                if (useDevServer) {
                    // Own the daemon lifecycle. Never reuse/stop the developer's
                    // shared daemon, or leave its cwd pointing at a deleted fixture.
                    const home = path.join(root, 'compiler-home');
                    await mkdir(home);
                    await symlink(path.join(originalHome || path.join(os.homedir(), '.elm-dev'), '0.19.1'),
                        path.join(home, '0.19.1'), process.platform === 'win32' ? 'junction' : 'dir');
                    process.env.ELM_DEV_HOME = home;
                }
                const originalFetch = globalThis.fetch;
                const daemonRequests = [];
                globalThis.fetch = (input, ...args) => {
                    const url = new URL(typeof input === 'string' ? input : input.url ?? input);
                    if (url.pathname === '/dev/js') daemonRequests.push(url);
                    return originalFetch(input, ...args);
                };
                t.after(async () => {
                    globalThis.fetch = originalFetch;
                    try {
                        if (browser) await browser.close();
                        if (vite) await vite.close();
                    } finally {
                        try {
                            if (useDevServer) await exec('elm-dev', ['dev', 'stop']);
                        } finally {
                            if (originalHome === undefined) delete process.env.ELM_DEV_HOME;
                            else process.env.ELM_DEV_HOME = originalHome;
                            await rm(root, { recursive: true, force: true });
                        }
                    }
                });
                await mkdir(path.join(root, 'src'));
                await writeFile(path.join(root, 'elm.json'), JSON.stringify(elmJson));
                const entry = path.join(root, 'src', 'Main.elm');
                await writeFile(entry, source(1));
                await writeFile(path.join(root, 'index.html'), `<!doctype html>
<meta http-equiv="Content-Security-Policy" content="script-src 'self'">
<div id="mount"></div><script type="module" src="/src/main.js"></script>`);
                await writeFile(path.join(root, 'src', 'main.js'), `
import Main from './Main.elm';
window.boots = (window.boots || 0) + 1;
window.messages = [];
window.app = Main.init({ node: document.getElementById('mount') });
window.app.ports.outgoing.subscribe(message => window.messages.push(message));
`);
                const plugin = elmDevPlugin({
                    useDevServer, mode: variant === 'dev' ? 'dev' : 'debug',
                    advancedDebugger: variant === 'advanced',
                });
                let previousCode;
                vite = await createServer({
                    root, configFile: false, logLevel: 'silent',
                    optimizeDeps: { noDiscovery: true, include: [] },
                    server: { host: '127.0.0.1', port: 0, watch: { ignored: ['**/compiler-home/**'] } },
                    plugins: [plugin, {
                        name: 'observe-private-scopes',
                        load(id) {
                            if (id.endsWith('/previous-wrapper.js') && previousCode) {
                                return { code: previousCode, map: { mappings: '' } };
                            }
                        },
                        transform(code, id) {
                            if (!id.split('?')[0].endsWith('.elm')) return null;
                            // Observe, but do not replace, the actual compiler exports and reload path.
                            return { code: code + observe, map: { mappings: '' } };
                        },
                    }],
                });
                await vite.listen();
                const origin = vite.resolvedUrls.local[0];
                browser = await chromium.launch({ headless: true });
                const page = await browser.newPage();
                const errors = [];
                page.on('pageerror', error => {
                    errors.push(error.message);
                    t.diagnostic(error.message);
                });
                page.on('console', message => {
                    if (message.type() === 'error') {
                        errors.push(message.text());
                        t.diagnostic(message.text());
                    }
                });
                page.on('response', async response => {
                    if (response.status() >= 500) t.diagnostic(await response.text());
                });
                await page.goto(origin);
                await page.waitForFunction(() => document.querySelector('#value')?.textContent.startsWith('revision-1:0:'));
                await page.waitForFunction(() => window.messages.includes('init'));
                await page.click('#elm-button');
                await page.waitForFunction(() => document.querySelector('#value')?.textContent.startsWith('revision-1:1:'));
                const initial = await page.evaluate(() => ({
                    boots: window.boots, messages: window.messages,
                    exports: window.exports[0] === window.scopes[0].Elm.Main,
                    global: typeof window.Elm.Main.init,
                    registrations: window.Elm.hot.x.length,
                    debugger: !!window.__ELM_DEV_DEBUGGER__,
                    debuggerRoots: document.querySelectorAll('#elm-dev-debugger-root').length,
                    debuggerApps: window.__ELM_DEV_DEBUGGER__?.listApps().length,
                }));
                assert.equal(initial.exports, true);
                assert.equal(initial.global, 'function');
                assert.deepEqual(initial.messages, ['init', '1']);
                assert.equal(initial.debugger, useDevServer && variant === 'advanced');
                assert.equal(daemonRequests.length, useDevServer ? 1 : 0,
                    'Daemon cases must not silently fall back to CLI');
                if (useDevServer) {
                    assert.equal(daemonRequests[0].searchParams.get('mode'), variant === 'dev' ? 'dev' : 'debug');
                    assert.equal(daemonRequests[0].searchParams.get('debugger'),
                        variant === 'dev' ? 'none' : variant === 'advanced' ? 'elm-dev' : 'elm');
                }
                if (initial.debugger) {
                    assert.equal(initial.debuggerRoots, 1);
                    assert.equal(initial.debuggerApps, 1);
                }
                await page.evaluate(() => { window.initialDebugger = window.__ELM_DEV_DEBUGGER__; });
                assert.deepEqual(errors, []);

                await t.test('repeated updates retain state and use fresh scopes', {
                    todo: useDevServer && variant === 'advanced'
                        ? 'Pre-existing advanced debugger duplicate global export; also reproduced with the previous new Function wrapper'
                        : false,
                }, async () => {
                    let count = 1;
                    for (const revision of [2, 3]) {
                        await writeFile(entry, source(revision));
                        await page.waitForFunction(({ revision, count }) =>
                            document.querySelector('#value')?.textContent.startsWith(`revision-${revision}:${count}:`),
                        { revision, count }, { timeout: 15000 });
                        await page.click('#elm-button');
                        count += revision;
                        await page.waitForFunction(({ revision, count }) =>
                            document.querySelector('#value')?.textContent.startsWith(`revision-${revision}:${count}:`),
                        { revision, count });
                        const state = await page.evaluate(() => ({
                            boots: window.boots, messages: window.messages,
                            scopes: window.scopes.length,
                            fresh: new Set(window.scopes).size === window.scopes.length
                                && new Set(window.scopes.map(scope => scope.Elm)).size === window.scopes.length,
                            exports: window.exports.every((entry, i) => entry === window.scopes[i].Elm.Main),
                            registrations: window.Elm.hot.x.length,
                            debugger: window.initialDebugger === window.__ELM_DEV_DEBUGGER__,
                            debuggerRoots: document.querySelectorAll('#elm-dev-debugger-root').length,
                            debuggerApps: window.__ELM_DEV_DEBUGGER__?.listApps().length,
                        }));
                        assert.equal(state.boots, 1, 'No page reload or importer reinitialization');
                        assert.equal(state.scopes, revision, 'Exactly one evaluation per update');
                        assert.equal(daemonRequests.length, useDevServer ? revision : 0);
                        assert.equal(state.fresh, true);
                        assert.equal(state.exports, true);
                        assert.equal(state.registrations, initial.registrations, 'No duplicate application initialization');
                        assert.equal(state.debugger, true);
                        assert.equal(state.debuggerRoots, initial.debuggerRoots);
                        assert.equal(state.debuggerApps, initial.debuggerApps);
                        assert.deepEqual(state.messages, revision === 2 ? ['init', '1', '3'] : ['init', '1', '3', '6']);
                    }
                    assert.deepEqual(errors, []);
                });
                const loaded = await plugin.load(entry);
                assert.deepEqual(loaded.map, { mappings: '' });
                const response = await fetch(new URL('/src/Main.elm?import', origin));
                const served = await response.text();
                assert.equal(response.status, 200);
                assert.doesNotMatch(served, /sourceMappingURL|const __elmCode|new Function\(__elmCode\)/);

                // Use the same compiler mode/path for the byte comparison. Daemon
                // hot.js is stripped by the plugin; it is not part of the program.
                let compiled;
                if (useDevServer) {
                    const { stdout } = await exec('elm-dev', ['dev', 'start']);
                    const { http } = JSON.parse(stdout);
                    const url = new URL(`http://${http.domain}:${http.port}/dev/js`);
                    url.search = new URLSearchParams({
                        dir: root, file: 'src/Main.elm', mode: variant === 'dev' ? 'dev' : 'debug',
                        debugger: variant === 'dev' ? 'none' : variant === 'advanced' ? 'elm-dev' : 'elm',
                    });
                    const result = await fetch(url);
                    assert.equal(result.status, 200);
                    compiled = await result.text();
                    const marker = compiled.indexOf('[elm-dev][hot]');
                    if (marker !== -1) {
                        const start = compiled.lastIndexOf('(function () {', marker);
                        const end = compiled.indexOf('})();', marker);
                        compiled = compiled.slice(0, start) + compiled.slice(end + 5);
                    }
                } else {
                    const output = path.join(root, 'compiled.js');
                    await exec('elm-dev', ['make', entry, `--output=${output}`,
                        ...(variant === 'dev' ? [] : ['--debug'])], { cwd: root });
                    compiled = await readFile(output, 'utf8');
                }
                assert.ok(loaded.code.includes(compiled), 'Compiler output embedded verbatim');
                const bytes = value => Buffer.byteLength(value);
                const overhead = bytes(loaded.code) - bytes(compiled);
                assert.ok(overhead > 0 && overhead < 1200, `Structural wrapper overhead: ${overhead}`);
                // Reconstruct the exact previous representation, keeping its
                // surrounding export/reload logic identical for comparison.
                const old = loaded.code.replace(
                    /\/\/ The compiler's strict IIFE[\s\S]*?\}\)\.call\(__elmScope\);/,
                    () => `new Function(__elmCode).call(__elmScope);`,
                ).replace('const __elmScope = {};', () => `const __elmCode = ${JSON.stringify(compiled)};\nconst __elmScope = {};`);
                previousCode = old;
                await writeFile(path.join(root, 'src', 'previous-wrapper.js'), '// Size measurement only\n');
                const before = await fetch(new URL('/src/previous-wrapper.js', origin));
                const beforeBody = await before.text();
                assert.equal(before.status, 200, beforeBody);
                assert.doesNotMatch(beforeBody, /sourceMappingURL/);
                t.diagnostic(JSON.stringify({
                    compiled: bytes(compiled), previousModule: bytes(old),
                    previousServedModule: bytes(beforeBody),
                    directModule: bytes(loaded.code),
                    servedModule: bytes(served.replace(observe, '')), overhead,
                }));
            });
    }
}
