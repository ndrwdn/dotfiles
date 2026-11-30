import { matchesKey } from '@earendil-works/pi-tui';

// Compatibility shim for npm:pi-vim 0.16.0. Load AFTER pi-vim in packages.
// These are upstream TypeScript-private methods, not a supported plugin API.
// If upstream changes their shape, leave the editor alone and warn once.
const PATCHED = Symbol.for('andrew.pi-vim-enter.compat.v1');
const METHODS = [
  'getMode', 'getLines', 'getCursor', 'isSubmitEnterInput',
  'handleNormalMode', 'takeTotalCount', 'moveCursorToLineStart',
  'moveCursorToFirstNonWhitespace',
];

export default function (pi) {
  pi.on('session_start', (_event, ctx) => {
    let warned = false;
    const warn = () => {
      if (warned) return;
      warned = true;
      ctx.ui.notify('pi-vim Enter compatibility patch not applied: incompatible editor or load order. Load npm:pi-vim before the shim; review it after upstream updates.', 'warning');
    };
    const previous = ctx.ui.getEditorComponent();
    if (typeof previous !== 'function') { warn(); return; }
    if (previous[PATCHED]) return;

    const factory = (tui, theme, kb) => {
      const editor = previous(tui, theme, kb);
      if (editor?.[PATCHED]) return editor;
      if (!editor || typeof kb?.matches !== 'function' ||
          METHODS.some(name => typeof editor[name] !== 'function') ||
          typeof editor.prefixCount !== 'string' ||
          typeof editor.pendingG !== 'boolean' || typeof editor.pendingZ !== 'boolean') {
        warn();
        return editor;
      }
      const normal = editor.handleNormalMode;
      // Upstream uses this same helper for Normal submission and for excluding
      // submission from dot-repeat recordings. Preserve that shared decision.
      editor.isSubmitEnterInput = function (data) {
        return kb.matches(data, 'tui.input.submit');
      };
      editor.handleNormalMode = function (data) {
        if (this.getMode() === 'normal' && !this.pendingG && !this.pendingZ &&
            !this.pendingOperator && !this.pendingMotion && !this.pendingReplace &&
            !this.pendingTextObject &&
            (data === '\r' || data.startsWith('\x1b[')) &&
            matchesKey(data, 'enter') && !kb.matches(data, 'tui.input.submit')) {
          const count = this.takeTotalCount(1);
          const current = this.getCursor().line;
          const target = Math.min(this.getLines().length - 1, current + count);
          if (target !== current) {
            this.moveCursorToLineStart(target);
            this.moveCursorToFirstNonWhitespace();
          }
          return;
        }
        return normal.call(this, data);
      };
      Object.defineProperty(editor, PATCHED, { value: true });
      return editor;
    };
    Object.defineProperty(factory, PATCHED, { value: true });
    ctx.ui.setEditorComponent(factory);
  });
}
