import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL, fileURLToPath } from 'node:url';
import { test } from 'node:test';

// Exercise the real installed npm extension through Pi's own TypeScript loader.
const agent = process.env.PI_CODING_AGENT_DIR || join(homedir(), '.pi/agent');
const version = readFileSync(join(agent, 'install/current-version'), 'utf8').trim();
const dist = join(agent, 'install/releases', version, 'node_modules/@earendil-works/pi-coding-agent/dist');
const { loadExtensions } = await import(pathToFileURL(join(dist, 'core/extensions/loader.js')));
const { createEventBus } = await import(pathToFileURL(join(dist, 'core/event-bus.js')));
const { KeybindingsManager } = await import(pathToFileURL(join(dist, 'core/keybindings.js')));
const tuiModule = await import(pathToFileURL(createRequire(join(dist, 'index.js')).resolve('@earendil-works/pi-tui')));
const shim = fileURLToPath(new URL('../agent/compat/pi-vim-enter.js', import.meta.url));
const loaded = await loadExtensions([join(agent, 'npm/node_modules/pi-vim/index.ts'), shim], process.cwd(), createEventBus());
assert.deepEqual(loaded.errors, [], 'both extensions must load');
const theme = { borderColor: s => s, fg: (_k, s) => s, bold: s => s };
const bindings = { 'tui.input.newLine': ['enter', 'ctrl+j'], 'tui.input.submit': 'shift+enter', 'app.editor.external': 'alt+e' };
const ESC = '\x1b';
const SUBMIT = '\x1b[13;2u';

async function setup(overrides = {}) {
  let factory;
  const warnings = [];
  const kb = new KeybindingsManager({ ...bindings, ...overrides });
  tuiModule.setKeybindings(kb);
  const ctx = { cwd: process.cwd(), hasUI: true, ui: {
    theme, notify: message => warnings.push(message),
    getEditorComponent: () => factory,
    setEditorComponent: next => { factory = next; },
  }};
  for (const extension of loaded.extensions)
    for (const handler of extension.handlers.get('session_start') || []) await handler({}, ctx);
  const create = () => {
    const editor = factory({ requestRender() {}, terminal: { rows: 40, cols: 80 } }, theme, kb);
    editor.setClipboardFn(() => {});
    editor.setClipboardReadFn(() => null);
    return editor;
  };
  const editor = create();
  const submitted = [];
  editor.onSubmit = text => submitted.push(text);
  return { editor, submitted, warnings, create, kb, ctx };
}
const send = (editor, ...keys) => keys.forEach(key => editor.handleInput(key));
function normal(editor, text = 'one\n   two\n last') {
  editor.setText(text);
  editor.handleInput(ESC);
  editor.state.cursorLine = 0;
  editor.state.cursorCol = 0;
}

test('dotfiles load npm pi-vim before its companion shim', () => {
  const settings = JSON.parse(readFileSync(new URL('../agent/settings.json', import.meta.url), 'utf8'));
  const packages = settings.packages;
  const vim = packages.indexOf('npm:pi-vim');
  assert.ok(vim >= 0);
  assert.ok(packages.indexOf('./compat/pi-vim-enter.js') > vim);
  assert.ok(!packages.some(p => typeof p === 'string' && p.includes('/projects/pi-vim')));
});

test('Enter moves existing logical lines; Shift+Enter submits', async () => {
  for (const enter of ['\r', '\x1b[13u']) {
    const { editor, submitted, warnings } = await setup();
    normal(editor);
    editor.render(8);
    editor.handleInput(enter);
    assert.equal(editor.getText(), 'one\n   two\n last');
    assert.deepEqual(editor.getCursor(), { line: 1, col: 3 });
    assert.equal(editor.getMode(), 'normal');
    assert.deepEqual(submitted, []);
    assert.deepEqual(warnings, []);
    editor.handleInput(SUBMIT);
    assert.deepEqual(submitted, ['one\n   two\n last']);
  }
});

test('counts clamp, are consumed, and EOF never edits or recalls history', async () => {
  const { editor } = await setup();
  normal(editor);
  editor.addToHistory('unwanted history');
  send(editor, '9', '\r');
  assert.deepEqual(editor.getCursor(), { line: 2, col: 1 });
  assert.equal(editor.prefixCount, '');
  editor.handleInput('\r');
  assert.equal(editor.getText(), 'one\n   two\n last');
  assert.deepEqual(editor.getCursor(), { line: 2, col: 1 });
});

test('pending commands cannot submit or insert a newline', async () => {
  for (const prefix of ['3', 'd', 'g', 'Z']) {
    for (const key of ['\r', SUBMIT]) {
      const { editor, submitted } = await setup();
      normal(editor);
      send(editor, prefix, key);
      assert.equal(editor.getText(), 'one\n   two\n last');
      assert.deepEqual(submitted, []);
      assert.equal(editor.pendingOperator, null);
      assert.equal(editor.pendingG, false);
      assert.equal(editor.pendingZ, false);
      assert.equal(editor.prefixCount, '');
    }
  }
});

test('Insert bindings and dot-repeat submission safety', async () => {
  const { editor, submitted } = await setup();
  send(editor, 'a', '\r', 'b');
  assert.equal(editor.getText(), 'a\nb');
  editor.handleInput(SUBMIT);
  assert.deepEqual(submitted, ['a\nb']);
  send(editor, 'c', ESC, '0', '.');
  assert.equal(editor.getText(), 'cc');
  assert.deepEqual(submitted, ['a\nb']);
});

test('factory recreation patches each instance; Alt+e remains Pi-owned', async () => {
  const { create } = await setup();
  for (let i = 0; i < 2; i++) {
    const editor = create();
    normal(editor);
    let opened = 0;
    editor.onAction('app.editor.external', () => { opened++; });
    editor.handleInput('\x1be');
    assert.equal(opened, 1);
    editor.handleInput('\r');
    assert.deepEqual(editor.getCursor(), { line: 1, col: 3 });
  }
});

test('default Enter submission and disabled submit bindings are respected', async () => {
  const defaults = await setup({ 'tui.input.submit': 'enter', 'tui.input.newLine': 'shift+enter' });
  normal(defaults.editor);
  defaults.editor.handleInput('\r');
  assert.deepEqual(defaults.submitted, ['one\n   two\n last']);
  const disabled = await setup({ 'tui.input.submit': [] });
  normal(disabled.editor);
  disabled.editor.handleInput(SUBMIT);
  assert.deepEqual(disabled.submitted, []);
  disabled.editor.handleInput('\r');
  assert.deepEqual(disabled.editor.getCursor(), { line: 1, col: 3 });
});

test('repeated shim setup is idempotent', async () => {
  const { editor, ctx } = await setup();
  const factory = ctx.ui.getEditorComponent();
  for (const handler of loaded.extensions[1].handlers.get('session_start')) await handler({}, ctx);
  assert.equal(ctx.ui.getEditorComponent(), factory);
  normal(editor);
  editor.handleInput('\r');
  assert.deepEqual(editor.getCursor(), { line: 1, col: 3 });
});

test('shim warns and leaves an incompatible editor unmodified', async () => {
  const extension = loaded.extensions[1];
  const original = { handleInput() {} };
  let factory = () => original;
  const warnings = [];
  const ctx = { hasUI: true, ui: {
    getEditorComponent: () => factory, setEditorComponent: next => { factory = next; },
    notify: message => warnings.push(message),
  }};
  for (const handler of extension.handlers.get('session_start')) await handler({}, ctx);
  assert.equal(factory({}, theme, new KeybindingsManager(bindings)), original);
  assert.equal(warnings.length, 1);
  assert.match(warnings[0], /compat|patch|incompatible/i);
  assert.equal(Object.hasOwn(original, 'isSubmitEnterInput'), false);
});
