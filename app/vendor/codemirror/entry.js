// Entry point of the CodeMirror bundle (see build.sh).
export { basicSetup } from 'codemirror';
export { EditorView, keymap, Decoration, ViewPlugin } from '@codemirror/view';
export { EditorState, EditorSelection, StateEffect, Compartment, Prec } from '@codemirror/state';
export { oneDark } from '@codemirror/theme-one-dark';
export { indentWithTab } from '@codemirror/commands';
export { StreamLanguage } from '@codemirror/language';
export { stex } from '@codemirror/legacy-modes/mode/stex';

// Collaboration: Yjs, its protocols, and its binding to the editor
export * as Y from 'yjs';
export * as syncProtocol from 'y-protocols/sync';
export * as awarenessProtocol from 'y-protocols/awareness';
export * as encoding from 'lib0/encoding';
export * as decoding from 'lib0/decoding';
export { yCollab, yUndoManagerKeymap } from 'y-codemirror.next';
export { IndexeddbPersistence } from 'y-indexeddb';

// basicSetup without the history of CodeMirror, for shared files: undo
// goes through Yjs, which undoes only local changes
import { lineNumbers, highlightActiveLineGutter, highlightSpecialChars, drawSelection, dropCursor,
    rectangularSelection, crosshairCursor, highlightActiveLine, keymap } from '@codemirror/view';
import { EditorState } from '@codemirror/state';
import { foldGutter, indentOnInput, syntaxHighlighting, defaultHighlightStyle, bracketMatching,
    foldKeymap } from '@codemirror/language';
import { defaultKeymap } from '@codemirror/commands';
import { highlightSelectionMatches, searchKeymap } from '@codemirror/search';
import { closeBrackets, autocompletion, closeBracketsKeymap, completionKeymap } from '@codemirror/autocomplete';
import { lintKeymap } from '@codemirror/lint';
import { yUndoManagerKeymap } from 'y-codemirror.next';
export const collabSetup = [
    lineNumbers(),
    highlightActiveLineGutter(),
    highlightSpecialChars(),
    foldGutter(),
    drawSelection(),
    dropCursor(),
    EditorState.allowMultipleSelections.of(true),
    indentOnInput(),
    syntaxHighlighting(defaultHighlightStyle, { fallback: true }),
    bracketMatching(),
    closeBrackets(),
    autocompletion(),
    rectangularSelection(),
    crosshairCursor(),
    highlightActiveLine(),
    highlightSelectionMatches(),
    keymap.of([
        ...closeBracketsKeymap,
        ...defaultKeymap,
        ...searchKeymap,
        ...yUndoManagerKeymap,
        ...foldKeymap,
        ...completionKeymap,
        ...lintKeymap,
    ]),
];
