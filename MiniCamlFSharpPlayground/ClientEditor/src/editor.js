import { Annotation, EditorState } from "@codemirror/state";
import { defaultKeymap, history, historyKeymap } from "@codemirror/commands";
import {
    bracketMatching,
    HighlightStyle,
    syntaxHighlighting,
} from "@codemirror/language";
import {
    drawSelection,
    EditorView,
    highlightActiveLine,
    highlightActiveLineGutter,
    highlightSpecialChars,
    keymap,
    lineNumbers,
} from "@codemirror/view";
import { tags } from "@lezer/highlight";
import { cpp } from "@codemirror/lang-cpp";
import { sexprLanguage } from "./sexprLanguage.js";

const externalChange = Annotation.define();

const highlight = HighlightStyle.define([
    { tag: tags.keyword, color: "#e7ad78", fontWeight: "600" },
    { tag: tags.bool, color: "#b8a7e8" },
    { tag: tags.number, color: "#b8a7e8" },
    { tag: tags.comment, color: "#82969f", fontStyle: "italic" },
    { tag: tags.bracket, color: "#7ed6c0" },
    { tag: tags.typeName, color: "#82b7d9" },
    { tag: tags.operator, color: "#e7ad78" },
    { tag: tags.variableName, color: "#d5e0e7" },
]);

const editorTheme = EditorView.theme({
    "&": {
        height: "100%",
        minHeight: "22rem",
        backgroundColor: "#17222d",
        color: "#d5e0e7",
        fontSize: "0.9rem",
    },
    ".cm-scroller": {
        overflow: "auto",
        fontFamily: '"SFMono-Regular", Consolas, "Liberation Mono", monospace',
        lineHeight: "1.65",
    },
    ".cm-content": {
        padding: "0.85rem 0",
        caretColor: "#7ed6c0",
    },
    ".cm-line": {
        padding: "0 1rem",
    },
    ".cm-gutters": {
        backgroundColor: "#17222d",
        color: "#8298a5",
        border: "none",
        borderRight: "1px solid #2a3945",
        paddingLeft: "0.35rem",
    },
    ".cm-activeLineGutter": {
        backgroundColor: "#22323f",
        color: "#b8c8d2",
    },
    ".cm-activeLine": {
        backgroundColor: "#22323f80",
    },
    ".cm-cursor, .cm-dropCursor": {
        borderLeftColor: "#7ed6c0",
    },
    "&.cm-focused": {
        outline: "2px solid #4db39c",
        outlineOffset: "-2px",
    },
    "&.cm-focused .cm-selectionBackground, .cm-selectionBackground": {
        backgroundColor: "#365b67 !important",
    },
    ".cm-selectionMatch": {
        backgroundColor: "#365b67",
    },
    ".cm-matchingBracket": {
        backgroundColor: "#315d53",
        outline: "1px solid #62b7a2",
    },
    ".cm-nonmatchingBracket": {
        backgroundColor: "#703b43",
    },
}, { dark: true });

export function replaceDocument(state, value) {
    return state.update({
        changes: { from: 0, to: state.doc.length, insert: value },
        annotations: externalChange.of(true),
    });
}

export function isExternalChange(transaction) {
    return Boolean(transaction.annotation(externalChange));
}

export function createEditorState(value, callbacks, {
    readOnly = false,
    ariaLabel = "Исходный код программы",
    language = "sexpr",
} = {}) {
    return EditorState.create({
        doc: value,
        extensions: [
            lineNumbers(),
            highlightActiveLineGutter(),
            highlightSpecialChars(),
            history(),
            drawSelection(),
            EditorState.allowMultipleSelections.of(true),
            EditorState.readOnly.of(readOnly),
            EditorView.editable.of(!readOnly),
            bracketMatching(),
            language === "c" ? cpp() : sexprLanguage,
            syntaxHighlighting(highlight),
            highlightActiveLine(),
            editorTheme,
            EditorView.contentAttributes.of({ "aria-label": ariaLabel }),
            EditorView.updateListener.of(update => {
                if (update.docChanged && !update.transactions.some(isExternalChange))
                    callbacks.invokeMethodAsync("OnDocumentChanged", update.state.doc.toString());
            }),
            keymap.of([
                {
                    key: "Mod-Enter",
                    run: () => {
                        callbacks.invokeMethodAsync("OnRunRequested");
                        return true;
                    },
                },
                ...defaultKeymap,
                ...historyKeymap,
            ]),
        ],
    });
}

export function createEditor(parent, value, callbacks, options) {
    let destroyed = false;
    const notify = (method, ...args) => {
        if (destroyed) return;
        callbacks.invokeMethodAsync(method, ...args).catch(error => {
            if (!destroyed) console.error(`Editor callback ${method} failed`, error);
        });
    };

    const view = new EditorView({
        parent,
        state: createEditorState(value, { invokeMethodAsync: notify }, options),
    });

    return {
        setValue(nextValue) {
            if (destroyed || view.state.doc.toString() === nextValue) return;
            view.dispatch(replaceDocument(view.state, nextValue));
        },
        destroy() {
            if (destroyed) return;
            destroyed = true;
            view.destroy();
        },
    };
}
