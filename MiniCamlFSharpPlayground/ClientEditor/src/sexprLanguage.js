import { LanguageSupport, StreamLanguage } from "@codemirror/language";

const keywords = new Set([
    "let", "let-rec", "if", "then", "else", "in", "lam", "λ", "rec-call!",
]);
const types = new Set(["i", "f", "u", "fn"]);
const operators = new Set([
    "+", "-", "*", "/", "+.", "-.", "*.", "/.", "=", "<>", "<", ">", "<=", ">=",
    "<-", "->", "new[]", "get[]", "set[]", "int_of_float", "float_of_int",
]);

const language = StreamLanguage.define({
    name: "minicaml",
    token(stream) {
        if (stream.eatSpace()) return null;
        if (stream.match(/^[()]/)) return "bracket";
        if (stream.match(/^;[^\s()]*/)) return "comment";
        if (stream.match(/^#[tf](?=\s|\)|$)/)) return "bool";
        if (stream.match(/^[+-]?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?/)) return "number";
        if (stream.match(/^[^\s()]+/)) {
            const word = stream.current();
            if (keywords.has(word)) return "keyword";
            if (types.has(word)) return "typeName";
            if (operators.has(word)) return "operator";
            return "variableName";
        }
        stream.next();
        return null;
    },
});

export const sexprLanguage = new LanguageSupport(language);
