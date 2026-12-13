import test from "node:test";
import assert from "node:assert/strict";
import { EditorState } from "@codemirror/state";
import { ensureSyntaxTree } from "@codemirror/language";
import { replaceDocument, isExternalChange } from "../src/editor.js";
import { sexprLanguage } from "../src/sexprLanguage.js";

test("external replacement is annotated and ordinary edits are not", () => {
    const state = EditorState.create({ doc: "(fib 6)" });
    const external = replaceDocument(state, "(fib 10)");

    assert.equal(external.state.doc.toString(), "(fib 10)");
    assert.equal(isExternalChange(external), true);

    const ordinary = state.update({ changes: { from: 5, to: 6, insert: "7" } });
    assert.equal(ordinary.state.doc.toString(), "(fib 7)");
    assert.equal(isExternalChange(ordinary), false);
});

test("S-expression language distinguishes educational tokens", () => {
    const state = EditorState.create({
        doc: "(if #t 12 (;comment 1))",
        extensions: [sexprLanguage],
    });
    const tree = ensureSyntaxTree(state, state.doc.length, 1000);

    assert.ok(tree);
    const names = [];
    tree.iterate({ enter: node => names.push(node.name) });

    for (const expected of ["keyword", "bool", "number", "comment", "bracket"])
        assert.ok(names.includes(expected), `missing ${expected} in ${names.join(", ")}`);
});
