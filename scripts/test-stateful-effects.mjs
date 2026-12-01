import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { cpSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const generator = join(root, "ext-generate/generator");
const templates = join(generator, "app/templates");
const fixture = join(root, "tests/stateful-effects");
const temporary = process.env.OPENCODE_TMPDIR || (process.env.OPENCODE_SESSION_ID ? join(tmpdir(), "opencode") : tmpdir());
mkdirSync(temporary, { recursive: true });
const work = mkdtempSync(join(temporary, "elm-dev-stateful-effects-"));
const require = createRequire(import.meta.url);
const compile = (cwd, input, output) =>
    execFileSync("elm", ["make", input, `--output=${output}`], { cwd, stdio: "inherit" });

try {
    const generatorJs = join(work, "generator.js");
    compile(generator, "main/Run.elm", generatorJs);
    const files = await new Promise((accept, reject) => {
        const app = require(generatorJs).Elm.Run.init({
            flags: {
                app: {
                    pages: [{
                        id: "Sample", moduleName: ["Page", "Test"], urlOnly: false,
                        route: { id: "Sample", url: "/", redirectFrom: [] },
                    }],
                    stores: [{ id: "Test" }],
                },
                "app-view": ["primary"],
                assets: null, theme: null, docs: null,
            },
        });
        app.ports.onSuccessSend.subscribe(accept);
        app.ports.onFailureSend.subscribe(reject);
    });
    cpSync(join(fixture, "elm.json"), join(work, "elm.json"));
    const src = join(work, "src");
    cpSync(join(templates, "customizable"), src, { recursive: true });
    cpSync(join(templates, "toHidden"), src, { recursive: true });
    for (const file of files) {
        const path = join(src, file.path);
        mkdirSync(dirname(path), { recursive: true });
        writeFileSync(path, file.contents);
    }
    for (const path of ["Page", "Store"]) {
        cpSync(join(fixture, path), join(src, path), { recursive: true });
    }
    // Also typecheck the complete, unmodified application template.
    const template = readFileSync(join(templates, "customizable/Main.elm"), "utf8");
    writeFileSync(join(src, "Scaffold.elm"), template.replace("module Main ", "module Scaffold "));
    compile(work, "src/Scaffold.elm", join(work, "scaffold.js"));
    // Exercise the shipped batch fold rather than a second test implementation.
    const toCmd = template.slice(template.indexOf("toCmd :"), template.indexOf("\n\nhttpTarget"));
    const main = readFileSync(join(fixture, "Main.elm"), "utf8") + "\n\n" +
        toCmd.replace("( model, Effect.toCmd options httpTarget effect )", "interpret stores options model effect");
    writeFileSync(join(src, "Main.elm"), main);
    const output = join(work, "app.js");
    compile(work, "src/Main.elm", output);

    // Replace only the browser host with a worker host. The generated app's real
    // init/update, Elm command scheduler, and message delivery remain untouched.
    let js = readFileSync(output, "utf8");
    const start = js.indexOf("function _Browser_application(impl)");
    assert.notEqual(start, -1);
    const body = js.indexOf("{", start) + 1;
    js = js.slice(0, body) + `
        var url = { protocol: { $: 'Http' }, host: 'localhost', port_: { $: 'Nothing' },
                    path: '/', query: { $: 'Nothing' }, fragment: { $: 'Nothing' } };
        globalThis.__stateful = {
            init: function(flags) { return A3(impl.init, flags, url, {}); },
            update: function(msg, model) { return A2(impl.update, msg, model); }
        };
        return _Platform_worker({
            init: function(flags) { return A3(impl.init, flags, url, {}); },
            update: impl.update,
            subscriptions: impl.subscriptions
        });
    ` + js.slice(body);
    writeFileSync(output, js);
    const Elm = require(output).Elm;
    const running = Elm.Main.init({ flags: true });
    const received = new Promise((accept, reject) => {
        const timeout = setTimeout(() => reject(new Error("Wrapped root message was not delivered")), 2000);
        running.ports.delivered.subscribe(value => { clearTimeout(timeout); accept(value); });
    });
    const driver = globalThis.__stateful;
    let model = driver.init(false).a;
    const list = value => value.$ === "[]" ? [] : [value.a, ...list(value.b)];
    const dict = value => value.$ === "RBEmpty_elm_builtin" ? [] :
        [...dict(value.d), [value.b, value.c], ...dict(value.e)];
    assert.deepEqual(list(model.app.order), ["first", "second"]);
    assert.deepEqual(dict(model.app.pending).map(([name, pending]) => [name, pending.id]), [["first", 0], ["second", 1]]);
    assert.equal(model.app.nextId, 2, "both callback registrations must survive initialization");
    // Dict size and allocated IDs are also checked via normal root update below.
    assert.equal(model.app.interpretations, 5);
    const pageId = { $: "Sample", a: {} };
    const cases = [
        ["root", { $: "Global", a: "root" }, ["root"]],
        ["clear-cache", { $: "PageCacheCleared" }, []],
        ["ignored-subscription", { $: "SubscriptionEventIgnored", a: "test" }, []],
        ["preload", { $: "Preload", a: pageId }, ["page-init"]],
        ["loaded", { $: "Loaded", a: pageId, b: { $: "Loaded", a: { $: "Sample", a: 10 }, b: { $: "None" } } }, []],
        ["page", { $: "ToSample", a: pageId, b: { $: "Tick" } }, ["page-update"]],
        ["store", { $: "StoreTest", a: { $: "Tick" } }, ["store-update"]],
        ["view", { $: "ViewUpdated", a: { $: "Push", a: { $: "Primary" }, b: pageId } }, ["page-init"]],
        ["broadcast", { $: "Broadcast", a: { $: "LogOut" } }, ["page-update"]],
        ["root-batch", { $: "Global", a: "batch" }, ["third", "fourth"]],
    ];
    for (const [name, msg, registrations] of cases) {
        const previous = model;
        model = driver.update(msg, model).a;
        assert.ok(model.app.interpretations > previous.app.interpretations, `${name} must retain the interpreted model`);
        assert.deepEqual(list(model.app.order), [...list(previous.app.order), ...registrations], `${name} must run the expected effects`);
        assert.equal(model.app.nextId, previous.app.nextId + registrations.length, `${name} must retain callback allocations`);
        assert.equal(model.key, previous.key, `${name} must preserve the navigation key`);
    }
    assert.equal(model.stores.test, 1, "interpretation must retain store updates");
    assert.equal(model.stores.viewing.primary.$, "Just", "interpretation must retain view changes");
    const pending = Object.fromEntries(dict(model.app.pending));
    assert.equal(pending.third.id, model.app.nextId - 2);
    assert.equal(pending.fourth.id, model.app.nextId - 1);
    const delivered = await received;
    assert.equal(delivered.msg, "delivered");
    assert.equal(delivered.pending, 2, "the wrapped root update must see both registered callbacks");
    assert.deepEqual(delivered.callbacks, ["first:response", "second:response"]);
    assert.equal(delivered.interpretations, 5, "the command must run against the retained initialization model");
    console.log("Stateful effect interpretation tests passed.");
} finally {
    delete globalThis.__stateful;
    rmSync(work, { recursive: true, force: true });
}
