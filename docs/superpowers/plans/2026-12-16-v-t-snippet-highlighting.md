# v_t CodeMirror Snippet Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Показать точное определение `v_t` из C prelude в readonly CodeMirror с подсветкой C.

**Architecture:** Общий `CodeEditor` получает необязательный параметр языка и передаёт его в JS. CodeMirror использует официальный `cpp()` для значения `c` и прежний `sexprLanguage` по умолчанию; страница генерации C получает статический readonly-сниппет и C-подсветку результата.

**Tech Stack:** Blazor WebAssembly 8, C#, CodeMirror 6, `@codemirror/lang-cpp`, Node.js test runner, esbuild.

**Spec:** `docs/superpowers/specs/2026-12-16-v-t-snippet-highlighting-design.md`

## Global Constraints

- Значение языка по умолчанию — `sexpr`; значение для этой страницы — `c`.
- Сниппет совпадает со строками 5–29 `std_prelude.txt` и доступен только для чтения.
- Не менять поведение редакторов на остальных страницах.
- Не выполнять коммиты и push.

## Review Focus

- Неизвестный язык не должен отключать редактор: JS по умолчанию использует `sexprLanguage`; проверить существующими JS-тестами.
- Readonly-сниппет должен запрещать ввод: проверить JS-тестом readonly и в браузере в Task 2.
- Сниппет не должен расходиться с prelude: сравнить его текст со строками ресурса в Task 2.
- Большой результат C должен сохранить обновление и прокрутку после смены парсера: проверить генерацию `tst9` в браузере в Task 2.

---

### Task 1: Выбор языка в CodeEditor

**Files:**
- Modify: `MiniCamlFSharpPlayground/ClientEditor/package.json`
- Modify: `MiniCamlFSharpPlayground/ClientEditor/package-lock.json`
- Modify: `MiniCamlFSharpPlayground/ClientEditor/src/editor.js`
- Modify: `MiniCamlFSharpPlayground/ClientEditor/test/editor.test.mjs`
- Modify: `MiniCamlFSharpPlayground/Controls/CodeEditor.razor.cs`
- Generated: `MiniCamlFSharpPlayground/wwwroot/js/editor.bundle.js`

**Interfaces:**
- Produces: параметр Blazor `Language: string = "sexpr"`; опция JS `language: string = "sexpr"` в `createEditorState` и `createEditor`.
- Consumes: существующие `ReadOnly`, `AriaLabel`, `Value` и JS interop.

- [ ] **Step 1: Добавить failing JS-тест C-парсера**

Создать состояние через `createEditorState("typedef enum min_caml_tag { UNIT_TAG } tag_t;", callbacks, { language: "c" })`, получить дерево через `ensureSyntaxTree` и проверить наличие узла `EnumSpecifier`, который выдаёт C/C++-парсер.

- [ ] **Step 2: Проверить RED**

Run: `npm test` in `MiniCamlFSharpPlayground/ClientEditor`
Expected: новый тест FAIL, поскольку опция `language` ещё игнорируется и используется S-expression parser.

- [ ] **Step 3: Подключить официальный C/C++-парсер**

Run: `npm install @codemirror/lang-cpp` in `MiniCamlFSharpPlayground/ClientEditor`.
Импортировать `cpp`, добавить опцию `language = "sexpr"` и выбирать `cpp()` только для `c`, иначе использовать `sexprLanguage`. Добавить `Language` в `CodeEditor` и передать его в объект настроек `createEditor`.

- [ ] **Step 4: Проверить GREEN и bundle**

Run: `npm test && npm run build` in `MiniCamlFSharpPlayground/ClientEditor`
Expected: все JS-тесты PASS, esbuild успешно обновляет bundle.

### Task 2: Сниппет v_t на странице генерации C

**Files:**
- Modify: `MiniCamlFSharpPlayground/Pages/CCodeGeneration.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/CCodeGeneration.razor.cs`

**Interfaces:**
- Consumes: `CodeEditor.Value`, `ReadOnly`, `AriaLabel` и `Language` из Task 1.
- Produces: `private const string ValueTypeDefinition` с текстом определения `v_t`.

- [ ] **Step 1: Добавить сниппет**

В code-behind поместить строки 5–29 `std_prelude.txt` в raw string constant `ValueTypeDefinition`. Сразу после абзаца о `v_t` добавить `CodeEditor` с `Value="ValueTypeDefinition"`, `ReadOnly="true"`, `Language="c"` и `AriaLabel="Определение значения v_t на C"`. После сниппета пояснить, что `tag` выбирает активное поле union, а `mem_t` хранит указатель на ячейки и длину. Редактору результата задать `Language="c"`.

- [ ] **Step 2: Проверить .NET**

Run: `dotnet build MiniCamlFSharp.sln --configuration Release -p:Platform="Any CPU" && dotnet test MiniCamlFSharp.sln --configuration Release --no-build -p:Platform="Any CPU"`
Expected: сборка успешна, все 19 тестов PASS.

- [ ] **Step 3: Проверить браузерный сценарий**

Запустить песочницу, открыть `/CCodeGeneration` и проверить: три редактора созданы без JS-ошибок; сниппет readonly и его C-узлы имеют классы подсветки; сгенерированный `tst9` начинается с двух комментариев и также подсвечивается как C; страница `/KNorm` по-прежнему создаёт редактируемый S-expression редактор. Остановить временный сервер после проверки.
