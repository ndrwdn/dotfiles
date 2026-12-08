import { InteractiveMode } from '@earendil-works/pi-coding-agent';
import { installBridge } from './background-status-bridge.mjs';

// Experimental: only the inspected Pi version is supported. Remove when core gains #11702.
export default function backgroundStatus(pi) {
  if (process.env.PI_BACKGROUND_STATUS === '0') return;
  const bridge = installBridge();
  const prototype = InteractiveMode?.prototype;
  const hookKey = Symbol.for('andrew.pi.background-status.ui-hook.v1');
  if (typeof prototype?.createExtensionUIContext !== 'function') {
    throw new Error('Background status shim: InteractiveMode hook unavailable');
  }
  if (!prototype[hookKey]) {
    const original = prototype.createExtensionUIContext;
    prototype.createExtensionUIContext = function (...args) {
      if (this.version === '1.8.0') {
        bridge.attach(this.programStatus, () => this.sessionManager.getSessionId());
      }
      return original.apply(this, args);
    };
    Object.defineProperty(prototype, hookKey, { value: true });
  }
  let timer;
  let unsubscribe;
  const stop = () => {
    // Headless/in-process child runtimes must not detach the interactive parent's reporter.
    if (timer === undefined) return;
    clearInterval(timer);
    timer = undefined;
    unsubscribe?.();
    unsubscribe = undefined;
    // Leave registry and factory hook installed for the replacement runtime.
    // The next UI context attaches the reporter again.
    bridge.detachAll();
  };
  pi.on('session_start', (_event, ctx) => {
    if (!ctx.hasUI || ctx.mode !== 'tui') return;
    clearInterval(timer);
    unsubscribe?.();
    timer = setInterval(bridge.refresh, 250);
    timer.unref?.();
    unsubscribe = pi.events.on('subagent:jobs-changed', bridge.refresh);
    if (bridge.describe(ctx.sessionManager.getSessionId()).reporters === 0) {
      ctx.ui.notify('Background status shim could not attach. Requires Pi 1.8.0; try a full restart.', 'warning');
    }
  });
  pi.on('session_shutdown', stop);
  pi.registerCommand('background-status', {
    description: 'Inspect experimental subagent terminal-status bridge; optional on/off',
    handler: async (args, ctx) => {
      const action = args.trim();
      if (action === 'off' || action === 'on') bridge.setEnabled(action === 'on');
      const state = bridge.describe(ctx.sessionManager.getSessionId());
      ctx.ui.notify(JSON.stringify(state, null, 2), 'info');
    },
  });
}
