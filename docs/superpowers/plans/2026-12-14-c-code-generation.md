# C Code Generation Page Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Добавить страницу песочницы, которая генерирует C-код из MiniCamlFSharp и показывает его в CodeMirror только для чтения.

**Architecture:** Существующий `CodeEditor` получает необязательные настройки режима чтения и доступной подписи. Новая Razor-страница использует его для обеих панелей и вызывает существующие `GenShared.pre_gen` и `GenC.f` с настройками CLI.

**Tech Stack:** Blazor WebAssembly 8, C#, CodeMirror 6, Node.js test runner, esbuild, F# Core library.

**Spec:** `docs/superpowers/specs/2026-12-14-c-code-generation-design.md`

## Global Constraints

- Использовать существующие компоненты и backend; новые зависимости не добавлять.
- Настройки: `inlining_threshold = 16`, `optimization_loop_limit = 100`, `ProgramShouldReturnUnit`.
- Интерфейс и пояснения — на русском языке.
- Результат генерации доступен только для чтения; страница не компилирует и не запускает C.
- Сохранить текущее поведение редактора исходного кода на остальных страницах.

## Review Focus

- Повторная генерация должна заменять предыдущий результат — проверить в браузере в Task 2.
- Пустой или ошибочный исходник должен показывать сообщение `DemoUtils` в панели результата — проверить в браузере в Task 2.
- Readonly-редактор должен запрещать ввод и сохранять выделение/прокрутку — проверить JS-тестом в Task 1 и вручную в Task 2.
- Большой C-файл с prelude должен прокручиваться внутри панели — проверить в браузере в Task 2.
- Существующие страницы должны получить прежний редактируемый CodeMirror без обязательных новых параметров — проверить JS-тестом значений по умолчанию в Task 1 и сборкой в Task 2.

---

### Task 1: Режим только для чтения в CodeEditor

**Files:**
- Modify: `MiniCamlFSharpPlayground/ClientEditor/src/editor.js`
- Modify: `MiniCamlFSharpPlayground/ClientEditor/test/editor.test.mjs`
- Modify: `MiniCamlFSharpPlayground/Controls/CodeEditor.razor.cs`
- Generated: `MiniCamlFSharpPlayground/wwwroot/js/editor.bundle.js`

**Interfaces:**
- Consumes: существующий `createEditor(parent, value, callbacks)` и Blazor JS interop.
- Produces: `createEditor(parent, value, callbacks, options)`, где `options` содержит `readOnly: boolean` и `ariaLabel: string`; параметры Blazor `ReadOnly: bool` и `AriaLabel: string`.

- [ ] **Step 1: Написать failing JS-тест**

В `editor.test.js` импортировать `createEditorState` из `editor.js` и через `node:test` и `node:assert/strict` проверить:
- по умолчанию `state.readOnly == false` и `state.facet(EditorView.editable) == true`;
- при `{ readOnly: true, ariaLabel: "Сгенерированный код на C" }` оба флага переключаются в readonly, а один из объектов `state.facet(EditorView.contentAttributes)` содержит переданную подпись в `aria-label`;
- исходный текст попадает в `state.doc.toString()`.

- [ ] **Step 2: Запустить тест и убедиться в исходном сбое**

Run: `npm test` in `MiniCamlFSharpPlayground/ClientEditor`
Expected: FAIL, поскольку функция создания состояния и настройки readonly ещё не реализованы.

- [ ] **Step 3: Реализовать минимальные настройки редактора**

Экспортировать `createEditorState(value, callbacks, options)` и использовать её в `createEditor`, чтобы тест работал без DOM. Добавить в состояние `EditorState.readOnly.of(readOnly)`, `EditorView.editable.of(!readOnly)` и переданный `aria-label`. В `CodeEditor.razor.cs` объявить необязательные параметры `ReadOnly` и `AriaLabel = "Исходный код программы"` и передать их четвёртым аргументом в `createEditor`.

- [ ] **Step 4: Проверить тесты и собрать bundle**

Run: `npm test && npm run build` in `MiniCamlFSharpPlayground/ClientEditor`
Expected: все JS-тесты PASS, esbuild успешно обновляет `wwwroot/js/editor.bundle.js`.

### Task 2: Страница генерации C

**Files:**
- Create: `MiniCamlFSharpPlayground/Pages/CCodeGeneration.razor`
- Create: `MiniCamlFSharpPlayground/Pages/CCodeGeneration.razor.cs`
- Modify: `MiniCamlFSharpPlayground/Layout/NavMenu.razor`

**Interfaces:**
- Consumes: `CodeEditor` из Task 1, `ResourceUtility`, `DemoUtils.Do`, `GenShared.pre_gen`, `GenC.f`.
- Produces: маршрут `/CCodeGeneration` и метод `Generate()`, записывающий текст в `_generatedText`.

- [ ] **Step 1: Добавить страницу и её code-behind**

Разметка повторяет текущие страницы проходов: заголовок «Генерация кода на C», схема `Cmm → GenC → Код на языке C`, краткое пояснение runtime/prelude, выбор демо, «Очистить», «Сгенерировать» и две панели. Исходник использует `@bind-Value="_srcText"`; результат — `Value="_generatedText" ReadOnly="true" AriaLabel="Сгенерированный код на C"`.

В code-behind отдельный список `tst1`–`tst9`, `tak`, `loop_idiom` и всех четырёх вариантов Mandelbrot загружает исходники через `ResourceUtility`. `Generate()` вызывает `DemoUtils.Do`, создаёт `GenShared.pre_gen_settings_t` со значениями из Global Constraints, выполняет `GenShared.pre_gen(input, settings)`, затем `GenC.f` и возвращает строку. `ChangeSelection` и `ClearInput` повторяют поведение соседних страниц.

- [ ] **Step 2: Добавить навигацию**

Добавить после «Интерпретатор» ссылку `href="CCodeGeneration"` с индексом `07` и подписью «Генерация C».

- [ ] **Step 3: Проверить сборку и тесты .NET**

Run: `dotnet build MiniCamlFSharp.sln --configuration Release && dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --configuration Release`
Expected: сборка успешна, все существующие тесты PASS.

- [ ] **Step 4: Проверить сценарий в браузере**

Run: `dotnet run --project MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj`
Открыть `/CCodeGeneration` и проверить:
- отдельный список содержит 15 примеров CodeGenTests, включая четыре варианта Mandelbrot, общий список на соседних страницах не содержит примера 18;
- выбор `tst1` заполняет исходник из встроенного ресурса, генерация выводит C с prelude и `min_caml_entry_point`;
- повторная генерация после смены демо заменяет результат;
- результат нельзя редактировать, его можно выделять и прокручивать;
- пустой ввод выводит понятную ошибку в панели результата;
- ссылка «Генерация C» активна, исходный редактор на существующей странице остаётся редактируемым.
