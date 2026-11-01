// Entry point of the CodeMirror bundle (see build.sh).
export { basicSetup } from 'codemirror';
export { EditorView, keymap } from '@codemirror/view';
export { EditorState } from '@codemirror/state';
export { indentWithTab } from '@codemirror/commands';
export { StreamLanguage } from '@codemirror/language';
export { stex } from '@codemirror/legacy-modes/mode/stex';
