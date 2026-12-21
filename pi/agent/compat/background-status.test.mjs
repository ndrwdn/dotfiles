import { test } from 'node:test';
import assert from 'node:assert/strict';
import { installBridge } from './background-status-bridge.mjs';
const version = process.env.PI_TEST_VERSION || '1.9.1';
const { ProgramStatusReporter } = await import(`/Users/andrew/.pi/agent/install/releases/${version}/node_modules/@earendil-works/pi-coding-agent/dist/modes/interactive/program-status-reporter.js`);
import { registerPiWebSessionLiveness } from '/Users/andrew/.pi/agent/npm/node_modules/pi-subagents/src/integrations/pi-web-session-liveness.js';

function setup() {
  const root = {};
  const bridge = installBridge(root);
  const reports = [];
  const reporter = new ProgramStatusReporter(() => ({ setProgramStatus: s => reports.push(s) }), () => 'test');
  bridge.attach(reporter, () => 'parent');
  return { root, bridge, reporter, reports };
}

test('owned activity prevents done until delivery and wake obligation clears', () => {
  const { root, bridge, reporter, reports } = setup();
  let active = true;
  root[bridge.registryKey].register({ name: 'pi-subagents', sessionId: 'parent', isActive: () => active });
  reporter.handleEvent({ type: 'agent_start' });
  reporter.handleEvent({ type: 'agent_settled', aborted: false });
  assert.equal(reports.at(-1).state, 'working');
  assert.ok(!reports.some(s => s.state === 'done'));
  // Parent takes responsibility before the obligation disappears.
  reporter.handleEvent({ type: 'agent_start' });
  active = false;
  bridge.refresh();
  assert.equal(reports.at(-1).state, 'working');
  reporter.handleEvent({ type: 'agent_settled', aborted: false });
  assert.equal(reports.at(-1).state, 'done');
});

test('dialogs, errors, unrelated sessions, release and disable retain correct semantics', () => {
  const { root, bridge, reporter, reports } = setup();
  root[bridge.registryKey].register({ name: 'pi-subagents', sessionId: 'other', isActive: () => true });
  reporter.handleEvent({ type: 'agent_settled', aborted: false });
  assert.equal(reports.at(-1).state, 'done');
  const release = root[bridge.registryKey].register({ name: 'pi-subagents', sessionId: 'parent', isActive: () => true });
  bridge.refresh();
  assert.equal(reports.at(-1).state, 'working');
  reporter.setBlocked('dialog', { kind: 'question', message: 'Answer?' });
  assert.equal(reports.at(-1).state, 'blocked');
  reporter.setBlocked('dialog', undefined);
  reporter.handleEvent({ type: 'message_end', message: { role: 'assistant', stopReason: 'error', errorMessage: 'failed' } });
  reporter.handleEvent({ type: 'agent_settled', aborted: false });
  assert.equal(reports.at(-1).state, 'error');
  reporter.handleEvent({ type: 'agent_start' });
  reporter.handleEvent({ type: 'agent_settled', aborted: false });
  bridge.setEnabled(false);
  assert.equal(reports.at(-1).state, 'done');
  bridge.setEnabled(true);
  assert.equal(reports.at(-1).state, 'working');
  release(); release(); bridge.refresh();
  assert.equal(reports.at(-1).state, 'done');
});

test('composes existing registry and old release cannot remove new registration', () => {
  let released = 0;
  const root = { [Symbol.for('@agegr/pi-web/session-liveness/v1')]: { version: 1, register: () => () => released++ } };
  const bridge = installBridge(root);
  const registry = root[bridge.registryKey];
  const old = registry.register({ name: 'pi-subagents', sessionId: 'parent', isActive: () => true });
  registry.register({ name: 'pi-subagents', sessionId: 'parent', isActive: () => true });
  old();
  assert.equal(bridge.describe('parent').providers.length, 1);
  assert.equal(released, 1);
  assert.equal(installBridge(root), bridge);
});

test('incompatible private reporter shape fails closed', () => {
  const bridge = installBridge({});
  assert.throws(() => bridge.attach({ report() {}, currentStatus() {} }, () => 'parent'),
    /Unsupported Pi ProgramStatusReporter shape/);
  assert.equal(bridge.describe('parent').reporters, 0);
});

test('actual installed pi-subagents integration registers with the bridge', () => {
  const key = Symbol.for('@agegr/pi-web/session-liveness/v1');
  const previous = globalThis[key];
  const bridge = installBridge(globalThis);
  try {
    const registration = registerPiWebSessionLiveness({ sessionId: 'probe', isActive: () => true });
    assert.equal(registration.registered, true);
    assert.equal(bridge.describe('probe').providers[0].active, true);
    registration.release();
    assert.equal(bridge.describe('probe').providers.length, 0);
  } finally {
    if (previous === undefined) delete globalThis[key]; else globalThis[key] = previous;
  }
});
