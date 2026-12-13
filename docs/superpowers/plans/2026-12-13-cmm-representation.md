# C-- Representation Page Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [x]`) syntax for tracking.

**Goal:** Добавить страницу `/CmmRepresentation`, которая показывает результат существующего прохода `CmmConv.f` в утверждённой структуре песочницы.

**Architecture:** Razor-компонент повторяет страницу `ClosureConversion`; code-behind продолжает её конвейер вызовом `CmmConv.f`. Навигация получает один новый пункт, оформление и интерактивные компоненты остаются общими.

**Tech Stack:** Blazor WebAssembly, C#, F# MiniCamlFSharpCore, CodeMirror, локальный Mermaid.

**Spec:** `docs/superpowers/specs/2026-12-13-cmm-representation-design.md`

## Global Constraints

- Сохранить структуру существующих страниц и русский текст без вкладок и дополнительных панелей.
- Использовать существующие `DemoUtils.Do`, `DemoProgramProvider`, `CodeEditor` и `LocalMermaidRender`.
- Не добавлять зависимости и не изменять компилятор.
- Не выполнять git commit или push без отдельного запроса пользователя.

## Review Focus

- Пустой или некорректный источник: ошибка должна отображаться в результате, страница должна оставаться работоспособной; проверяется в Task 1, Step 5.
- Кортежи и замыкания: вывод должен содержать операции с памятью и `min_caml_alloc_vector`; проверяется в Task 1, Step 5.
- Повторное преобразование: `Id.Id.reset()` должен сохранять воспроизводимость имён; проверяется в Task 1, Step 5.
- Mermaid: схема должна отображаться через существующий локальный рендерер; проверяется в Task 1, Step 5.
- Прямой маршрут и мобильная раскладка: страница должна открываться из меню и напрямую, редактор и результат должны иметь равную высоту; проверяется в Task 2, Step 3.

---

### Task 1: Страница преобразования в C--

**Files:**
- Create: `MiniCamlFSharpPlayground/Pages/CmmRepresentation.razor`
- Create: `MiniCamlFSharpPlayground/Pages/CmmRepresentation.razor.cs`

**Interfaces:**
- Consumes: `CmmConv.CmmConv.f`, `ClosureRepresentationConv.ClosureRepresentationConv.f`, `DemoUtils.Do(in string, out string, Func<string,string>)`.
- Produces: маршрут `/CmmRepresentation`, partial class `CmmRepresentation`, обработчик `Convert()`.

- [x] **Step 1: Проверить исходное отсутствие маршрута**

Открыть `/CmmRepresentation` в опубликованной песочнице. Ожидается отсутствие страницы представления C--.

- [x] **Step 2: Создать Razor-разметку**

Повторить структуру `Pages/ClosureConversion.razor`: `PageTitle` и `h1` «Представление C--», Mermaid-переход `ClosureRepresentation` → `Cmm`, последовательные абзацы о блоках, присваиваниях, памяти и `min_caml_alloc_vector`, общий список примеров, кнопки «Очистить» и «Преобразовать», `CodeEditor`, результат и `LocalMermaidRender`.

- [x] **Step 3: Создать code-behind**

Скопировать проверенный конвейер `ClosureConversion.Convert()` и после `ClosureRepresentationConv.f(kNorm)` вызвать `CmmConv.f(...)`. Вернуть `program.ToString()`; сохранить `Id.Id.reset()`, лимит 100 итераций и обработку ошибок через `DemoUtils.Do`.

- [x] **Step 4: Собрать страницу**

Run: `dotnet build MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release`
Expected: сборка завершается с кодом 0.

- [x] **Step 5: Проверить преобразование в браузере**

На `/CmmRepresentation` проверить Mermaid и CodeMirror; преобразовать пример 4 и убедиться в наличии `MemoryGet`, `MemoryPut`, `min_caml_alloc_vector`; преобразовать пример 14 и убедиться в выводе функций и операций с памятью. Повторить преобразование и сравнить вывод. Проверить пустой и некорректный источник, затем восстановление валидным примером.

### Task 2: Навигация и итоговая проверка

**Files:**
- Modify: `MiniCamlFSharpPlayground/Layout/NavMenu.razor`

**Interfaces:**
- Consumes: маршрут `/CmmRepresentation` из Task 1.
- Produces: пункт меню `05 C--`; интерпретатор получает номер `06`.

- [x] **Step 1: Добавить пункт меню**

Добавить `NavLink` на `CmmRepresentation` между замыканиями и интерпретатором, сохранив существующую разметку и стили.

- [x] **Step 2: Запустить стандартные проверки**

Run: `dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --configuration Release`
Expected: все 18 тестов проходят.

Run: `dotnet publish MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release`
Expected: публикация завершается с кодом 0, результат находится в `MiniCamlFSharpPlayground/bin/Release/net8.0/publish/wwwroot`.

- [x] **Step 3: Проверить готовую публикацию**

Открыть страницу из меню и напрямую по `/CmmRepresentation`. Проверить номера пунктов, успешное преобразование, отсутствие ошибок браузера и равную высоту редактора и результата на desktop и mobile.
