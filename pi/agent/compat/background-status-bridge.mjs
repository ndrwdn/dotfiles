// Experimental stable Pi 1.x.x status shim. No terminal writes: the host reporter remains authoritative.
const STATE_KEY = Symbol.for('andrew.pi.background-status.v1');
const REGISTRY_KEY = Symbol.for('@agegr/pi-web/session-liveness/v1');

export function installBridge(root = globalThis) {
  if (root[STATE_KEY]) return root[STATE_KEY];
  const previous = root[REGISTRY_KEY];
  if (previous && (previous.version !== 1 || typeof previous.register !== 'function')) {
    throw new Error('Unsupported existing session-liveness registry');
  }
  const providers = new Map();
  const reporters = new Map();
  let enabled = true;
  let lastError;
  const describe = sessionId => {
    const entries = [];
    for (const provider of providers.values()) {
      if (provider.sessionId !== sessionId || provider.name !== 'pi-subagents') continue;
      try { entries.push({ name: provider.name, active: provider.isActive() === true }); }
      catch (error) { lastError = String(error); entries.push({ name: provider.name, active: false, error: lastError }); }
    }
    return { enabled, sessionId, providers: entries, reporters: reporters.size, lastError };
  };
  const refresh = () => {
    for (const reporter of reporters.keys()) {
      try { reporter.report(); } catch (error) { lastError = String(error); }
    }
  };
  const registry = {
    version: 1,
    register(provider) {
      if (!provider || typeof provider.sessionId !== 'string' || typeof provider.isActive !== 'function') {
        throw new Error('Invalid session-liveness registration');
      }
      const releasePrevious = previous?.register.call(previous, provider);
      const key = `${provider.name}\0${provider.sessionId}`;
      providers.set(key, provider);
      // Do not report synchronously: callers finish initializing after registration.
      let released = false;
      return () => {
        if (released) return;
        released = true;
        if (providers.get(key) === provider) providers.delete(key);
        if (typeof releasePrevious === 'function') releasePrevious();
      };
    },
  };
  const bridge = {
    registryKey: REGISTRY_KEY,
    describe,
    refresh,
    setEnabled(value) { enabled = value; refresh(); },
    attach(reporter, getSessionId) {
      if (reporters.has(reporter)) { reporters.get(reporter).getSessionId = getSessionId; return; }
      if (typeof reporter?.currentStatus !== 'function' || typeof reporter?.report !== 'function'
          || !('runActive' in reporter) || !('restingStatus' in reporter)) {
        throw new Error('Unsupported Pi ProgramStatusReporter shape');
      }
      const entry = { getSessionId, original: reporter.currentStatus };
      reporters.set(reporter, entry);
      reporter.currentStatus = function (...args) {
        const status = entry.original.apply(this, args);
        // Match #11702: dialogs, compaction, running parents and final errors keep precedence.
        if (!enabled || !['done', 'idle'].includes(status.state)) return status;
        const live = describe(entry.getSessionId()).providers.some(provider => provider.active);
        return live ? { state: 'working', message: this.getSessionName() } : status;
      };
    },
    detachAll() {
      for (const [reporter, entry] of reporters) reporter.currentStatus = entry.original;
      reporters.clear();
    },
  };
  root[REGISTRY_KEY] = registry;
  root[STATE_KEY] = bridge;
  return bridge;
}
