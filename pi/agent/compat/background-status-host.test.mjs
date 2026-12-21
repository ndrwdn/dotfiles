import { test } from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

const version = process.env.PI_TEST_VERSION || '1.9.1';
const dist = `/Users/andrew/.pi/agent/install/releases/${version}/node_modules/@earendil-works/pi-coding-agent/dist`;
const { discoverAndLoadExtensions, InteractiveMode } = await import(`${dist}/bundle/index.js`);
const { ProgramStatusReporter } = await import(`${dist}/modes/interactive/program-status-reporter.js`);
const agentDir = await mkdtemp(join(tmpdir(), 'pi-background-status-test-'));
try {
  const result = await discoverAndLoadExtensions(
    [new URL('./background-status.js', import.meta.url).pathname], tmpdir(), agentDir);
  assert.deepEqual(result.errors, []);
  assert.equal(result.extensions.length, 1);
} finally {
  await rm(agentDir, { recursive: true, force: true });
}

test('real bundled loader patches the host class, with disable and reattachment', async () => {
  const reports = [];
  const reporter = new ProgramStatusReporter(() => ({ setProgramStatus: s => reports.push(s) }), () => 'host');
  const host = { version, programStatus: reporter, sessionManager: { getSessionId: () => 'host-test' } };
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
  bridge.detachAll();
});

// Accept stable 1.x.x by policy; reject other majors, prereleases and malformed versions.
for (const [hostVersion, expected] of [
  ['1.8.0', 'working'], ['1.9.0', 'working'], ['1.9.1', 'working'], ['1.9.99', 'working'],
  ['1.0.0', 'working'], ['1.8.1', 'working'], ['1.10.0', 'working'], ['1.99.999', 'working'],
  ['0.9.0', 'done'], ['2.0.0', 'done'], ['2.9.0', 'done'],
  ['1.9.0-beta.1', 'done'], ['1.9.0+build.1', 'done'],
  ['1.09.0', 'done'], ['1.9.01', 'done'], ['1.9.1\n', 'done'],
  ['1.9', 'done'], ['1.9.1.0', 'done'], ['v1.9.1', 'done'],
  ['garbage', 'done'], [undefined, 'done'],
]) {
  test(`version ${JSON.stringify(hostVersion)} reports ${expected} with background work`, () => {
    const bridge = globalThis[Symbol.for('andrew.pi.background-status.v1')];
    const reports = [];
    const reporter = new ProgramStatusReporter(() => ({ setProgramStatus: s => reports.push(s) }), () => 'host');
    const release = globalThis[bridge.registryKey].register({
      name: 'pi-subagents', sessionId: 'version-test', isActive: () => true,
    });
    try {
      InteractiveMode.prototype.createExtensionUIContext.call({
        version: hostVersion, programStatus: reporter,
        sessionManager: { getSessionId: () => 'version-test' },
      });
      reporter.handleEvent({ type: 'agent_settled', aborted: false });
      assert.equal(reports.at(-1).state, expected);
    } finally {
      release();
      bridge.detachAll();
    }
  });
}
