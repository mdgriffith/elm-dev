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

function source(revision, program = 'element') {
    return `port module Main exposing (main)
import Browser
import Html exposing (button, div, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Html.Lazy
port outgoing : String -> Cmd msg
type Msg = Increment | NoOp
main : Program () Int Msg
main =
    Browser.${program}
        { init = \\${program === 'application' ? '_ _ _' : '_'} -> ( 0, outgoing "init" )
        , subscriptions = \\_ -> Sub.none
        , update = update
        , view = ${program === 'element' ? '\\n -> Html.Lazy.lazy view n' : `\\n -> { title = "revision-${revision}", body = [ Html.Lazy.lazy view n ] }`}
        ${program === 'application' ? ', onUrlRequest = \\_ -> NoOp\n        , onUrlChange = \\_ -> NoOp' : ''}
        }

update msg n =
    case msg of
        Increment ->
            ( n + ${revision}, outgoing (String.fromInt (n + ${revision})) )

        NoOp ->
            ( n, Cmd.none )

view n =
    div []
        [ button [ class "elm-button", onClick Increment ] [ text "increment" ]
        , div [ class "value" ] [ text ("revision-${revision}:" ++ String.fromInt n ++ ":雪 \\"quoted\\" \\\\ path") ]
        ]
`;
}

// Real compiler + real daemon (when requested), never fake compiler fixtures.
// Requires elm-dev on PATH and Playwright Chromium installed in this app.
const cases = [false, true].flatMap(useDevServer =>
    ['dev', 'debug', 'advanced'].map(variant => ({ useDevServer, variant, program: 'element' })));
cases.push(
    { useDevServer: true, variant: 'advanced', program: 'document' },
    { useDevServer: true, variant: 'advanced', program: 'application' },
    { useDevServer: true, variant: 'advanced', program: 'element', multiple: true },
);
for (const { useDevServer, variant, program, multiple = false } of cases) {
        test(`direct development wrapper: ${useDevServer ? 'daemon' : 'CLI'}/${variant}/${program}${multiple ? '/two instances' : ''}`,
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
                await writeFile(entry, source(1, program));
                await writeFile(path.join(root, 'index.html'), `<!doctype html>
<meta http-equiv="Content-Security-Policy" content="script-src 'self'">
<div id="mount"></div><script type="module" src="/src/main.js"></script>`);
                await writeFile(path.join(root, 'src', 'main.js'), `
import Main from './Main.elm';
window.boots = (window.boots || 0) + 1;
window.messages = [];
window.app = Main.init({ node: document.getElementById('mount') });
window.app.ports.outgoing.subscribe(message => window.messages.push(message));
${multiple ? `
const host = document.createElement('section');
host.id = 'secondary';
const mount = document.createElement('div');
host.appendChild(mount);
document.body.appendChild(host);
window.secondary = Main.init({ node: mount });
window.secondaryMessages = [];
window.secondary.ports.outgoing.subscribe(message => window.secondaryMessages.push(message));
` : ''}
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
                await page.waitForFunction(() => document.querySelector('.value')?.textContent.startsWith('revision-1:0:'));
                await page.waitForFunction(() => window.messages.includes('init'));
                await page.locator('.elm-button').first().click();
                await page.waitForFunction(() => document.querySelector('.value')?.textContent.startsWith('revision-1:1:'));
                if (multiple) {
                    await page.click('#secondary .elm-button');
                    await page.click('#secondary .elm-button');
                    await page.waitForFunction(() => document.querySelector('#secondary .value')?.textContent.startsWith('revision-1:2:'));
                }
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
                    assert.equal(initial.debuggerApps, multiple ? 2 : 1);
                }
                await page.evaluate(() => {
                    window.initialDebugger = window.__ELM_DEV_DEBUGGER__;
                    window.initialDebuggerUi = window.__ELM_DEV_DEBUGGER_APP__;
                    window.initialAppIds = window.initialDebugger?.listApps().map(app => app.id);
                    window.observations = [];
                    if (window.initialDebugger) {
                        for (const id of window.initialAppIds) {
                            window.initialDebugger.getApp(id).listen(event => window.observations.push({ id, type: event.type }));
                        }
                    }
                });
                assert.deepEqual(errors, []);

                await t.test('repeated updates retain state and use fresh scopes', async () => {
                    let count = 1;
                    let secondaryCount = 2;
                    for (const revision of [2, 3]) {
                        await writeFile(entry, source(revision, program));
                        await page.waitForFunction(({ revision, count }) =>
                            document.querySelector('.value')?.textContent.startsWith(`revision-${revision}:${count}:`),
                        { revision, count }, { timeout: 15000 });
                        if (program !== 'element') assert.equal(await page.title(), `revision-${revision}`);
                        await page.locator('.elm-button').first().click();
                        count += revision;
                        await page.waitForFunction(({ revision, count }) =>
                            document.querySelector('.value')?.textContent.startsWith(`revision-${revision}:${count}:`),
                        { revision, count });
                        if (multiple) {
                            await page.waitForFunction(({ revision, secondaryCount }) =>
                                document.querySelector('#secondary .value')?.textContent.startsWith(`revision-${revision}:${secondaryCount}:`),
                            { revision, secondaryCount });
                            await page.click('#secondary .elm-button');
                            secondaryCount += revision;
                            await page.waitForFunction(({ revision, secondaryCount }) =>
                                document.querySelector('#secondary .value')?.textContent.startsWith(`revision-${revision}:${secondaryCount}:`),
                            { revision, secondaryCount });
                        }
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
                            debuggerUi: window.initialDebuggerUi === window.__ELM_DEV_DEBUGGER_APP__,
                            appIds: window.__ELM_DEV_DEBUGGER__?.listApps().map(app => app.id),
                            initialAppIds: window.initialAppIds,
                            snapshots: window.__ELM_DEV_DEBUGGER__?.listApps().map(app => ({
                                messages: app.messageCount,
                                model: window.__ELM_DEV_DEBUGGER__.getApp(app.id).latest().model,
                                observedUpdates: window.observations.filter(event => event.id === app.id && event.type === 'update').length,
                            })),
                            initializations: window.__ELM_DEV_DEBUGGER__?.events.filter(event => event.type === 'init').length,
                            globalModules: Object.keys(window.Elm),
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
                        assert.equal(state.debuggerUi, true);
                        if (initial.debugger) {
                            // Lazy snapshots publish on the next animation frame.
                            // Every compilation introduces a fresh view function,
                            // so it must add a profiled function to each live app.
                            await page.waitForFunction(revision =>
                                window.__ELM_DEV_DEBUGGER__.listApps().every(app =>
                                    window.__ELM_DEV_DEBUGGER__.getApp(app.id).latest().lazy.length === revision),
                            revision);
                            assert.deepEqual(state.appIds, state.initialAppIds, 'Registry identities survive HMR');
                            assert.equal(state.initializations, multiple ? 2 : 1);
                            assert.deepEqual(state.globalModules, ['Main'], 'Debugger UI must not pollute application exports');
                            assert.deepEqual(state.snapshots[0], {
                                messages: revision, model: { kind: 'number', value: String(count) },
                                observedUpdates: revision - 1,
                            });
                            if (multiple) {
                                assert.deepEqual(state.snapshots[1], {
                                    messages: revision + 1, model: { kind: 'number', value: String(secondaryCount) },
                                    observedUpdates: revision - 1,
                                });
                            }
                        }
                        assert.deepEqual(state.messages, revision === 2 ? ['init', '1', '3'] : ['init', '1', '3', '6']);
                    }
                    if (initial.debugger) {
                        const debuggerUi = page.locator('#elm-dev-debugger-root');
                        await debuggerUi.getByRole('button').click();
                        // Timeline buttons include an event-number prefix.
                        await debuggerUi.getByRole('button', { name: /Increment/ }).first().waitFor();
                        await debuggerUi.getByRole('button', { name: 'Minimize', exact: true }).click();
                    }
                    if (multiple) {
                        await page.evaluate(() => {
                            const host = document.createElement('section');
                            host.id = 'late';
                            const mount = document.createElement('div');
                            host.appendChild(mount);
                            document.body.appendChild(host);
                            window.late = window.Elm.Main.init({ node: mount });
                            window.lateMessages = [];
                            window.late.ports.outgoing.subscribe(message => window.lateMessages.push(message));
                        });
                        await page.waitForFunction(() => window.lateMessages.includes('init'));
                        await writeFile(entry, source(4, program));
                        await page.waitForFunction(() =>
                            document.querySelector('.value')?.textContent.startsWith('revision-4:6:')
                            && document.querySelector('#secondary .value')?.textContent.startsWith('revision-4:7:')
                            && document.querySelector('#late .value')?.textContent.startsWith('revision-4:0:'));
                        await page.click('#late .elm-button');
                        await page.waitForFunction(() => document.querySelector('#late .value')?.textContent.startsWith('revision-4:4:'));
                        const lateState = await page.evaluate(() => ({
                            boots: window.boots,
                            instances: window.Elm.hot.x.length,
                            apps: window.__ELM_DEV_DEBUGGER__.listApps().length,
                            inits: window.__ELM_DEV_DEBUGGER__.events.filter(event => event.type === 'init').length,
                            roots: document.querySelectorAll('#elm-dev-debugger-root').length,
                            sameUi: window.initialDebuggerUi === window.__ELM_DEV_DEBUGGER_APP__,
                            scopes: window.scopes.length,
                            messages: window.lateMessages,
                        }));
                        assert.deepEqual(lateState, {
                            boots: 1, instances: 3, apps: 3, inits: 3, roots: 1,
                            sameUi: true, scopes: 4, messages: ['init', '4'],
                        });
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
