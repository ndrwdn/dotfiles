# Experimental background terminal status shim

Enabled in `/Users/andrew/.pi/agent/settings.json` via `/Users/andrew/.pi/agent/compat/background-status.js`.

Restart Pi, then run `/background-status`. Expect `reporters: 1` and a `pi-subagents` provider. During an async child or pending delivery, the provider should report `active: true`; the root terminal status should stay working across parent settlement. Once results are consumed and the parent settles, it should return to done.

- `/background-status off`: immediately restore stock status calculation.
- `/background-status on`: enable again.
- `PI_BACKGROUND_STATUS=0 pi`: do not install the shim in a fresh process.
- Permanent removal: remove the extension path from settings and restart Pi. Prototype hooks and the liveness registry deliberately persist in memory across reloads; restart fully removes them.

## Scope and limitations

Only attaches to Pi 1.8.0's inspected private reporter shape. No installed packages are modified. This does not add the proposed public `beginBackgroundWork()` API: it directly connects the reporter to pi-subagents' existing host-liveness callback. It does not alter `ctx.isIdle()`, agent lifecycle, cancellation or result delivery.

Dialogs and final parent errors retain precedence. The callback is consulted synchronously before a root idle/done report, preventing the known premature-done sequence. A 250ms timer and job-change events refresh status while the parent is idle.

The versioned pi-web session-liveness registry is composed with an existing compatible registry, if present. Registering enables pi-subagents' existing retained-nested-route tracking as it would for a pi-web host. Only pi-subagents registrations matching the current session UUID affect status.

This is a liveness-based prototype, not a proved exact ownership contract. Explicit fire-and-forget work, session recovery, held wake-ups after Escape, and complex nested workflows still need real-world validation. A pending notice deliberately held after abort can keep status working; use `/background-status off` to bypass that behavior. Provider failures fall back to stock reporting and appear in diagnostics as `lastError`.

## Verification

`node --test /Users/andrew/.pi/agent/compat/background-status*.test.mjs`

Tests cover the actual installed reporter, prevention of intermediate done, result-to-parent handoff, dialogs/errors, session isolation, disable/re-enable, registry composition/release, the installed pi-subagents registration adapter, and class identity through Pi's bundled extension loader. They do not launch real model-backed children.
