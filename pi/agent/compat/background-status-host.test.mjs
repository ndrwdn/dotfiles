import { test } from 'node:test';
import assert from 'node:assert/strict';
import { discoverAndLoadExtensions, InteractiveMode } from '/Users/andrew/.pi/agent/install/releases/1.8.0/node_modules/@earendil-works/pi-coding-agent/dist/bundle/chunks/chunk-F5RK6SS3.js';
import { ProgramStatusReporter } from '/Users/andrew/.pi/agent/install/releases/1.8.0/node_modules/@earendil-works/pi-coding-agent/dist/modes/interactive/program-status-reporter.js';

test('real bundled loader patches the host class, with disable and reattachment', async () => {
  const result = await discoverAndLoadExtensions(
    ['/Users/andrew/.pi/agent/compat/background-status.js'], '/tmp', '/tmp/pi-background-status-empty-agent');
  assert.deepEqual(result.errors, []);
  assert.equal(result.extensions.length, 1);
  const reports = [];
  const reporter = new ProgramStatusReporter(() => ({ setProgramStatus: s => reports.push(s) }), () => 'host');
  const host = { version: '1.8.0', programStatus: reporter, sessionManager: { getSessionId: () => 'host-test' } };
  InteractiveMode.prototype.createExtensionUIContext.call(host);
  const bridge = globalThis[Symbol.for('andrew.pi.background-status.v1')];
  assert.ok(bridge, 'extension loader must share the host global');
  const release = globalThis[bridge.registryKey].register({name: 'pi-subagents', sessionId: 'host-test', isActive: () => true});
  reporter.handleEvent({ type: 'agent_settled', aborted: false });
  assert.equal(reports.at(-1).state, 'working');
  bridge.detachAll();
  reporter.report();
  assert.equal(reports.at(-1).state, 'done');
  InteractiveMode.prototype.createExtensionUIContext.call(host);
  reporter.report();
  assert.equal(reports.at(-1).state, 'working');
  release();
  bridge.refresh();
  assert.equal(reports.at(-1).state, 'done');
});
