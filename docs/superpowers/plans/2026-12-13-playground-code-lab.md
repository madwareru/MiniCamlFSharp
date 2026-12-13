# Playground Code Lab Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Переработать песочницу в «Лабораторию кода» с локальным CodeMirror 6, общим исходником между этапами, вкладками проходов и адаптивным учебным интерфейсом.

**Architecture:** Blazor WebAssembly хранит текущую программу в scoped-сервисе `ProgramWorkspace`; четыре страницы используют общие Razor-компоненты редактора, выбора примера и панелей. CodeMirror собирается через npm/esbuild в версионируемый ES-модуль `wwwroot/js/editor.bundle.js`, поэтому runtime и стандартная .NET-сборка не зависят от CDN или Node.js. Существующие вызовы F# компилятора сохраняются и скрываются за единым действием выбранной операции.

**Tech Stack:** .NET 8, Blazor WebAssembly, C#, Razor, CSS, CodeMirror 6, JavaScript ES modules, esbuild, Node.js built-in `node:test`, NUnit для существующих тестов.

**Spec:** `docs/superpowers/specs/2026-12-13-playground-code-lab-design.md`

## Global Constraints

- Все проекты остаются на `net8.0`; UI и пояснения пишутся на русском языке.
- Не добавлять UI-библиотеку, runtime CDN, localStorage, автозапуск или новые возможности компилятора.
- Сохранить Blazorade.Mermaid, Razor code-behind и текущие демонстрационные программы.
- `dotnet build` и `dotnet publish` обязаны работать без Node.js; готовый JS-бандл включается в репозиторий.
- Новые JS-зависимости фиксируются через `package-lock.json`; `node_modules` не версионируется.
- Старый результат не очищается при редактировании, а получает пометку «Показан результат для предыдущей версии кода».
- Все состояния и действия доступны с клавиатуры и не выражены только цветом.
- Не менять F#-файлы и их порядок в `.fsproj`.

## Review Focus

- **Программная замена примера:** не должна порождать повторное пользовательское изменение и цикл Blazor ↔ JS; Task 1, Step 1 проверяет annotation внешнего изменения, Task 2, Step 7 проверяет реальный выбор примера.
- **Навигация с изменённой программой:** тот же текст должен появиться во всех четырёх этапах без повторного ввода; Task 3, Step 5 проверяет сквозной переход.
- **Отмена замены изменённого примера:** исходник и выбранный ключ должны остаться прежними; Task 2, Step 7 проверяет оба ответа диалога.
- **Девять проходов KNorm:** вкладка обязана вызывать именно выбранную последовательность и помечать старый результат устаревшим; Task 4, Step 4 проверяет каждую операцию и смену вкладки после запуска.
- **Узкий экран и длинный вывод:** после запуска должна открыться вкладка «Результат», длинный текст прокручивается внутри панели без горизонтальной прокрутки страницы; Task 5, Step 6 проверяет это в браузере.

---

### Task 1: Локальный CodeMirror и проверяемая JS-граница

**Files:**
- Create: `MiniCamlFSharpPlayground/ClientEditor/package.json`
- Create: `MiniCamlFSharpPlayground/ClientEditor/package-lock.json`
- Create: `MiniCamlFSharpPlayground/ClientEditor/build.mjs`
- Create: `MiniCamlFSharpPlayground/ClientEditor/src/editor.js`
- Create: `MiniCamlFSharpPlayground/ClientEditor/src/sexprLanguage.js`
- Create: `MiniCamlFSharpPlayground/ClientEditor/test/editor.test.mjs`
- Create: `MiniCamlFSharpPlayground/wwwroot/js/editor.bundle.js` (собранный файл)
- Modify: `.gitignore`

**Interfaces:**
- Produces JS: `createEditor(parent: HTMLElement, value: string, callbacks: DotNetObjectReference): { setValue(value: string): void, destroy(): void }`.
- JS вызывает .NET: `callbacks.invokeMethodAsync("OnDocumentChanged", value)` для пользовательского ввода и `callbacks.invokeMethodAsync("OnRunRequested")` для `Ctrl/Cmd + Enter`.
- Produces for tests: `replaceDocument(state: EditorState, value: string): Transaction` и `isExternalChange(transaction: Transaction): boolean` из `editor.js`; `sexprLanguage` из `sexprLanguage.js`.
- Produces scripts: `npm test` запускает `node --test`, `npm run build` собирает `src/editor.js` в `../wwwroot/js/editor.bundle.js` как ESM.

- [ ] **Step 1: Подготовить npm-скрипты и написать падающие Node-тесты**

Создать `package.json` со scripts `test`/`build`, установить и зафиксировать CodeMirror 6 пакеты, необходимые для `EditorView`, базовой настройки, `StreamLanguage`, подсветки и истории; `esbuild` указать devDependency. Затем добавить в `test/editor.test.mjs` два теста через `node:test` и `node:assert/strict`:

1. `external replacement is annotated and ordinary edits are not`: создать `EditorState` с `(fib 6)`, применить `replaceDocument(state, "(fib 10)")`, проверить новый документ и `isExternalChange(transaction) === true`; обычный `state.update({changes: ...})` должен дать `false`.
2. `S-expression language distinguishes educational tokens`: создать состояние с `sexprLanguage` и текстом `(if #t 12 (;comment 1))`, построить дерево через `ensureSyntaxTree`, проверить наличие узлов для keyword, boolean, number, comment и bracket.

- [ ] **Step 2: Запустить тесты и убедиться в ожидаемом сбое**

Run: `npm test` в `MiniCamlFSharpPlayground/ClientEditor`.
Expected: FAIL, поскольку `src/editor.js` и `src/sexprLanguage.js` ещё не существуют.

- [ ] **Step 3: Реализовать модули редактора**

Реализовать:

- компактный `StreamLanguage` для скобок, целых и вещественных чисел, `#t/#f`, `(; ... )`, ключевых форм языка и идентификаторов;
- тёмную тему редактора, номера строк, активную строку, `highlightSpecialChars`, историю и сопоставление скобок;
- `Annotation` для внешней замены документа; `setValue` не делает dispatch, если значение уже совпадает;
- `updateListener`, который игнорирует транзакции с внешней annotation;
- keymap `Mod-Enter` и корректное уничтожение `EditorView`.

- [ ] **Step 4: Запустить тесты и сборку бандла**

Run: `npm test && npm run build` в `ClientEditor`.
Expected: оба теста PASS; `wwwroot/js/editor.bundle.js` создан без ошибок и не содержит импортов с внешних URL.

- [ ] **Step 5: Исключить служебные файлы**

Добавить в `.gitignore` строки `.superpowers/` и `**/node_modules/`. Проверить `git status --short`: `package.json`, lockfile, исходники, тест и бандл видимы, `node_modules` и макеты скрыты.

- [ ] **Step 6: Commit**

```bash
git add .gitignore docs/superpowers/specs/2026-12-13-playground-code-lab-design.md docs/superpowers/plans/2026-12-13-playground-code-lab.md MiniCamlFSharpPlayground/ClientEditor MiniCamlFSharpPlayground/wwwroot/js/editor.bundle.js
git commit -m "feat: add local CodeMirror editor bundle"
```

### Task 2: Общее состояние и вертикальный сценарий SExpr

**Files:**
- Create: `MiniCamlFSharpPlayground/ProgramWorkspace.cs`
- Create: `MiniCamlFSharpPlayground/Controls/CodeEditor.razor`
- Create: `MiniCamlFSharpPlayground/Controls/CodeEditor.razor.cs`
- Create: `MiniCamlFSharpPlayground/Controls/ExamplePicker.razor`
- Create: `MiniCamlFSharpPlayground/Controls/WorkspacePanels.razor`
- Modify: `MiniCamlFSharpPlayground/Program.cs`
- Modify: `MiniCamlFSharpPlayground/_Imports.razor`
- Modify: `MiniCamlFSharpPlayground/DemoUtils.cs`
- Modify: `MiniCamlFSharpPlayground/Pages/SExprParser.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/SExprParser.razor.cs`

**Interfaces:**
- Produces `ProgramWorkspace`: `string SourceText { get; }`, `string SelectedDemoKey { get; }`, `bool IsModified { get; }`, `event Action? Changed`, `void SetSource(string value)`, `void SelectDemo(string key)`, `void ResetDemo()`.
- Produces `CodeEditor`: параметры `string Value`, `EventCallback<string> ValueChanged`, `EventCallback RunRequested`; `[JSInvokable] Task OnDocumentChanged(string value)`, `[JSInvokable] Task OnRunRequested()`, `IAsyncDisposable`.
- Produces `ExamplePicker`: единый selector примера и подтверждаемый reset; использует `ProgramWorkspace` и `IJSRuntime`.
- Produces `WorkspacePanels`: `RenderFragment Source`, `RenderFragment Result`, метод `void ShowResult()`; CSS-атрибут активной мобильной панели.
- Produces `DemoUtils.TryDo(string input, out string result, Func<string, string> func): bool`; `false` означает исключение, текст ошибки остаётся русским.
- Produces `SExprOperation`: `Tokenize`, `Parse`; `RunCurrent()` вызывает соответствующий существующий путь.

- [ ] **Step 1: Реализовать и зарегистрировать `ProgramWorkspace`**

Хранить источник и ключ в scoped-сервисе. `IsModified` сравнивает текст с выбранным примером; собственный непустой текст без примера также считается изменённым. Все три мутации уведомляют `Changed` только при фактическом изменении. Зарегистрировать сервис в `Program.cs` и добавить `Controls` в `_Imports.razor`.

- [ ] **Step 2: Реализовать `CodeEditor` поверх Task 1**

При первом рендере импортировать `./js/editor.bundle.js` и вызвать `createEditor` с `DotNetObjectReference`. В `OnParametersSetAsync` вызывать `setValue` только для внешне изменённого `Value`. Пробрасывать `ValueChanged` и `RunRequested`, защититься от повторной инициализации, игнорировать поздние callbacks после dispose, а при dispose уничтожить editor, module и object reference.

- [ ] **Step 3: Реализовать общие picker и панели**

`ExamplePicker` показывает доступный `label`, список `DemoProgramProvider.DemoKeysAndCaptions`, состояние «Изменено» и кнопку «Сбросить изменения». Перед заменой или сбросом изменённого текста вызывать `confirm`; при отмене не менять сервис и восстанавливать прежний `value` select.

`WorkspacePanels` содержит кнопки «Код»/«Результат» для мобильной раскладки, области `Source`/`Result` и `ShowResult()`. На широком экране обе области видимы независимо от активной мобильной вкладки.

- [ ] **Step 4: Перевести SExpr на общий сценарий**

Заменить `_srcText` на `ProgramWorkspace.SourceText`, объединить «Токенизировать» и «Разобрать текст» во вкладки `SExprOperation` и одну кнопку «Разобрать». Добавить состояния результата `Empty/Success/Error`, `_resultStale` и `role="alert"` для ошибки. Подписаться на `Workspace.Changed`, отписаться в `IDisposable`; после запуска вызвать `WorkspacePanels.ShowResult()`.

Добавить `DemoUtils.TryDo`; старый `Do` пока сохранить для остальных страниц. Разметку учебного текста пока не переписывать.

- [ ] **Step 5: Собрать решение**

Run: `dotnet build MiniCamlFSharp.sln --configuration Release`.
Expected: PASS без ошибок C#/Razor; warning о несуществующем JS-файле отсутствует.

- [ ] **Step 6: Запустить песочницу для ручной проверки**

Run: `dotnet run --project MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj`.
Expected: сайт доступен на адресе из вывода; консоль браузера не содержит ошибок импорта редактора.

- [ ] **Step 7: Проверить SExpr и защиту изменений**

В браузере выбрать Fibonacci, отредактировать аргумент, запустить обе операции кнопкой и `Ctrl/Cmd + Enter`. Проверить подсветку и номера строк, «Изменено», устаревание результата после ввода, ошибку на незакрытой скобке, подтверждение reset. При отмене смены примера код и select остаются прежними; при подтверждении редактор обновляется один раз без возврата старого текста.

- [ ] **Step 8: Commit**

```bash
git add MiniCamlFSharpPlayground/Program.cs MiniCamlFSharpPlayground/_Imports.razor MiniCamlFSharpPlayground/ProgramWorkspace.cs MiniCamlFSharpPlayground/Controls MiniCamlFSharpPlayground/DemoUtils.cs MiniCamlFSharpPlayground/Pages/SExprParser.razor MiniCamlFSharpPlayground/Pages/SExprParser.razor.cs
git commit -m "feat: add shared playground editor workflow"
```

### Task 3: Общий исходник для AST и интерпретатора

**Files:**
- Modify: `MiniCamlFSharpPlayground/Pages/ASTParsing.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/ASTParsing.razor.cs`
- Modify: `MiniCamlFSharpPlayground/Pages/KNormInterpreter.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/KNormInterpreter.razor.cs`

**Interfaces:**
- Consumes: все компоненты и `ProgramWorkspace` из Task 2, включая `TryDo` и `WorkspacePanels.ShowResult()`.
- Produces `ASTOperation`: `Parse`, `InferTypes`; `RunCurrent()` сохраняет существующие правила `Typing` и `Id.Id.reset()`.
- Интерпретатор предоставляет единый `Run()` с прежней оптимизацией и вычислением результата.

- [ ] **Step 1: Перевести AST на общие компоненты**

Удалить локальный `_srcText`, selector и отдельные полноширинные кнопки. Добавить вкладки `ASTOperation`, одну кнопку «Разобрать», общий результат со статусами и устареванием. Подписка и dispose повторяют контракт Task 2.

- [ ] **Step 2: Перевести интерпретатор на общие компоненты**

Использовать общий исходник и picker, сохранить одну операцию «Запустить» и прежнюю последовательность компиляции/оптимизации. Показывать `Empty/Success/Error`, stale-пометку и мобильный результат через общие компоненты.

- [ ] **Step 3: Собрать песочницу**

Run: `dotnet build MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release`.
Expected: PASS; старый `DemoUtils.Do` используется только страницей KNorm.

- [ ] **Step 4: Проверить операции AST и интерпретатора**

На действующем локальном сайте запустить обе операции AST для корректного Fibonacci и для программы с ошибкой типов; затем запустить интерпретатор. Проверить, что после изменения исходника прежний вывод остаётся с пометкой, а новый запуск её снимает.

- [ ] **Step 5: Проверить общий код при навигации**

Выбрать Fibonacci, заменить `(fib 6)` на `(fib 7)`, последовательно открыть SExpr → AST → Интерпретатор → SExpr. На каждой странице ожидается `(fib 7)` без повторного выбора примера; после reset на любой странице остальные получают `(fib 6)` при переходе.

- [ ] **Step 6: Commit**

```bash
git add MiniCamlFSharpPlayground/Pages/ASTParsing.razor MiniCamlFSharpPlayground/Pages/ASTParsing.razor.cs MiniCamlFSharpPlayground/Pages/KNormInterpreter.razor MiniCamlFSharpPlayground/Pages/KNormInterpreter.razor.cs
git commit -m "feat: share source across AST and interpreter"
```

### Task 4: Вкладки девяти проходов KNorm

**Files:**
- Modify: `MiniCamlFSharpPlayground/Pages/KNorm.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/KNorm.razor.cs`
- Modify: `MiniCamlFSharpPlayground/DemoUtils.cs`

**Interfaces:**
- Consumes: `ProgramWorkspace`, `CodeEditor`, `ExamplePicker`, `WorkspacePanels`, `DemoUtils.TryDo` из Task 2.
- Produces `KNormOperation`: `KNormalize`, `AlphaConvert`, `BetaReduce`, `Reassoc`, `Inline`, `ConstFold`, `DeadCodeEliminate`, `CommonSubElimination`, `Optimize`.
- Produces `RunCurrent()` с одним `switch`, сохраняющим последовательности вызовов из текущих девяти методов, порог встраивания `16` и лимит цикла `100`.

- [ ] **Step 1: Объединить вычисление проходов**

Заменить девять почти одинаковых обработчиков на выбранную `KNormOperation` и `RunCurrent()`. Каждая ветка использует ровно текущую цепочку F#-вызовов; `Id.Id.reset()` выполняется один раз до выбранной цепочки. Удалить локальный `_srcText`.

- [ ] **Step 2: Создать вкладки и общий результат**

Добавить девять доступных кнопок с русскими названиями из существующей страницы, полосу с собственной горизонтальной прокруткой, кнопку «Применить проход», общий picker и `WorkspacePanels`. Исправить `h1` на «К-нормальная форма». Смена вкладки помечает имеющийся результат stale, но не запускает код.

- [ ] **Step 3: Удалить старый helper и собрать**

Удалить неиспользуемый `DemoUtils.Do`, оставив только `TryDo`.
Run: `dotnet build MiniCamlFSharp.sln --configuration Release`.
Expected: PASS; поиск `DemoUtils.Do` не даёт результатов.

- [ ] **Step 4: Проверить каждую операцию**

Для Fibonacci последовательно выбрать и запустить все девять вкладок; ожидается успешный результат именно выбранного представления. Для `Optimize` проверить завершение цикла. После результата `AlphaConvert` переключиться на `BetaReduce`: старый текст остаётся с stale-пометкой до нового запуска. `Ctrl/Cmd + Enter` запускает выбранную вкладку.

- [ ] **Step 5: Commit**

```bash
git add MiniCamlFSharpPlayground/Pages/KNorm.razor MiniCamlFSharpPlayground/Pages/KNorm.razor.cs MiniCamlFSharpPlayground/DemoUtils.cs
git commit -m "refactor: present KNorm passes as workspace tabs"
```

### Task 5: Визуальная система, навигация и учебная компоновка

**Files:**
- Modify: `MiniCamlFSharpPlayground/Layout/MainLayout.razor`
- Modify: `MiniCamlFSharpPlayground/Layout/MainLayout.razor.css`
- Modify: `MiniCamlFSharpPlayground/Layout/NavMenu.razor`
- Modify: `MiniCamlFSharpPlayground/Layout/NavMenu.razor.css`
- Modify: `MiniCamlFSharpPlayground/wwwroot/css/app.css`
- Modify: `MiniCamlFSharpPlayground/wwwroot/index.html`
- Modify: `MiniCamlFSharpPlayground/App.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/Home.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/SExprParser.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/ASTParsing.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/KNorm.razor`
- Modify: `MiniCamlFSharpPlayground/Pages/KNormInterpreter.razor`

**Interfaces:**
- Consumes: рабочая разметка и `WorkspacePanels` из Tasks 2–4.
- Produces общие CSS-классы оболочки, toolbar, operation tabs, status/error, editor/result panels, hints и `<details>`; последующий UI не должен требовать inline `style`.
- Сохраняет маршруты `/`, `/SExprParser`, `/ASTParsing`, `/KNorm`, `/KNormInterpreter`.

- [ ] **Step 1: Заменить шаблонную оболочку**

Собрать тёмную боковую навигацию `λ MiniCaml` с обзором и четырьмя пронумерованными этапами; на экранах до `1024px` использовать верхний заголовок и существующее доступное меню. Удалить Microsoft About, добавить DeepWiki `https://deepwiki.com/madwareru/MiniCamlFSharp`. Активный пункт обозначить фоном, текстом и `aria-current` через `NavLink`.

- [ ] **Step 2: Ввести общую визуальную систему**

В `app.css` определить палитру из спецификации, системные шрифты, моноширинный код, размеры панелей, focus-visible, статусы и `prefers-reduced-motion`. Удалить шаблонные градиенты и inline-стили рабочих страниц. Сохранить Bootstrap как базовый слой, но оформить собственные компоненты.

- [ ] **Step 3: Сделать адаптивную рабочую область**

От `1024px` показывать editor/result в grid с большей долей редактора; ниже `768px` показывать одну область по активному состоянию `WorkspacePanels`. Результат и редактор получают собственную прокрутку, длинные идентификаторы не расширяют страницу. После `ShowResult()` на мобильном видна панель результата.

- [ ] **Step 4: Перестроить главную страницу**

Добавить короткое введение, реальный небольшой S-expression-пример и четыре карточки-ссылки на этапы. Полное описание и существующий Mermaid разместить в секции «Как устроен компилятор»; JS и .NET IL оставить помеченными `todo`. Не добавлять маршруты несуществующих backend'ов.

- [ ] **Step 5: Встроить учебный контент в рабочие страницы**

На каждой странице оставить короткое введение и практическую подсказку над рабочей областью, а в панели результата показать краткое пояснение выбранного прохода. Сгруппировать существующие подробные абзацы и Mermaid в `<details>` без потери технического смысла; для KNorm отдельно выделить «Как работают оптимизации». Привести classDefs Mermaid к новой читаемой палитре. Обновить NotFound, `lang="ru"`, title, loading и Blazor error UI на русском.

- [ ] **Step 6: Проверить визальные и доступные сценарии**

На локальном сайте проверить ширины `1440`, `1024`, `768`, `390px`: меню, полосу девяти вкладок, редактор, длинный результат и Mermaid. На `390px` после запуска должна открыться вкладка «Результат» без горизонтальной прокрутки body. Пройти Tab/Shift+Tab по меню, picker, операциям и запуску; проверить видимый фокус, `role="alert"` и читаемость статусов.

- [ ] **Step 7: Commit**

```bash
git add MiniCamlFSharpPlayground/Layout MiniCamlFSharpPlayground/wwwroot/css/app.css MiniCamlFSharpPlayground/wwwroot/index.html MiniCamlFSharpPlayground/App.razor MiniCamlFSharpPlayground/Pages
git commit -m "feat: redesign playground as educational code lab"
```

### Task 6: Сквозная проверка публикуемого результата

**Files:**
- Modify только по результатам найденных дефектов: файлы Tasks 1–5.

**Interfaces:**
- Consumes весь предыдущий результат; новых интерфейсов не появляется.

- [ ] **Step 1: Запустить автоматические проверки**

Run: `npm test` в `ClientEditor`, затем из корня `dotnet test MiniCamlFSharp.sln --configuration Release`.
Expected: JS-тесты PASS; существующие NUnit-тесты PASS; ожидаемое сообщение VSTest об отсутствии тестов в корневом CLI не считается ошибкой.

- [ ] **Step 2: Проверить стандартную публикацию без Node.js**

Run: `dotnet publish MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release`.
Expected: PASS; `bin/Release/net8.0/publish/wwwroot/js/editor.bundle.js` существует, команда не вызывает npm.

- [ ] **Step 3: Выполнить полный пользовательский сценарий**

Выбрать Fibonacci, изменить аргумент, пройти SExpr → AST → KNorm → Интерпретатор, запустить операции на каждом этапе и проверить сохранение исходника. Проверить отмену/подтверждение замены примера, reset, stale-результат, ошибку разбора, повторную навигацию, `Ctrl/Cmd + Enter` и отсутствие JS-ошибок после ухода со страницы.

- [ ] **Step 4: Проверить автономность и мобильный режим**

В DevTools Network перезагрузить приложение: запросы CodeMirror идут только к локальному `editor.bundle.js`; внешних editor CDN нет. На `390px` повторить запуск, чтение длинного результата, возврат к коду и сброс примера.

- [ ] **Step 5: Убрать артефакты и зафиксировать исправления**

Проверить `git status --short`; не добавлять `bin`, `obj`, `node_modules`, `.superpowers` или пользовательские untracked-файлы. Если проверки выявили дефект, исправить его в owning task files и повторить соответствующий шаг. Затем при наличии исправлений:

```bash
git add MiniCamlFSharpPlayground
git commit -m "fix: polish playground integration"
```
