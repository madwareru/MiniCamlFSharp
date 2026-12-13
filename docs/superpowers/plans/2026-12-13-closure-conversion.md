# Closure Conversion Page Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Добавить страницу `/ClosureConversion`, показывающую результат существующего прохода конверсии замыканий для выбранной или написанной пользователем программы.

**Architecture:** Новая Razor-страница повторяет восстановленную структуру KNorm и использует отдельный code-behind класс. Существующий конвейер компилятора вызывается из песочницы без изменений; навигация добавляет страницу между KNorm и интерпретатором.

**Tech Stack:** .NET 8, Blazor WebAssembly, C#, Razor, F# `MiniCamlFSharpCore`, существующие CodeMirror и Mermaid.

**Spec:** `docs/superpowers/specs/2026-12-13-closure-conversion-design.md`

## Global Constraints

- Не менять восстановленную структуру существующих страниц и поведение компилятора.
- Использовать русский язык интерфейса и существующие стили, компоненты и демонстрационные программы.
- Не добавлять зависимости, общее состояние страниц, вкладки и новые проходы компилятора.
- Оптимизационный цикл использует лимит ровно 100 итераций, как `KNorm.razor.cs`.

## Review Focus

- Функция без свободных переменных должна давать `ApplyDirect`; проверяется примером 10 в Task 1, Step 5.
- Функция, захватывающая значение, должна давать `LetClosure` и непустой `free_vars`; проверяется примером 14 в Task 1, Step 5.
- Пустой и синтаксически неверный источник должен показывать сообщение `Возникла ошибка` без падения приложения; проверяется в Task 1, Step 5.
- Большой результат должен прокручиваться внутри панели, высоты редактора и результата должны совпадать; проверяется в Task 1, Step 5.
- Ошибка прохода не должна оставлять устаревший успешный результат без сообщения; каждый запуск перезаписывает `_parsedText` через `DemoUtils.Do` и проверяется повторным запуском после ошибки в Task 1, Step 5.

---

### Task 1: Страница конверсии замыканий

**Files:**
- Create: `MiniCamlFSharpPlayground/Pages/ClosureConversion.razor`
- Create: `MiniCamlFSharpPlayground/Pages/ClosureConversion.razor.cs`
- Modify: `MiniCamlFSharpPlayground/Layout/NavMenu.razor:31-36`

**Interfaces:**
- Consumes: `DemoProgramProvider.DemoKeysAndCaptions`, `DemoProgramProvider.GetDemoText(string)`, `DemoUtils.Do(in string, out string, Func<string,string>)`, `<CodeEditor @bind-Value="_srcText" />`, `ClosureRepresentationConv.ClosureRepresentationConv.f`.
- Produces: маршрут `/ClosureConversion`; приватные обработчики `ChangeSelection(ChangeEventArgs)`, `ClearInput()`, `Convert()`; пункт меню `Замыкания` с индексом 04 и интерпретатор с индексом 05.

- [ ] **Step 1: Запустить failing browser smoke check**

В свежей Release-публикации открыть `/ClosureConversion` и проверить наличие заголовка `Конверсия замыканий` и кнопки `Преобразовать`.

Expected: FAIL — маршрут и элементы отсутствуют.

- [ ] **Step 2: Реализовать code-behind страницы**

Создать `partial class ClosureConversion` с полями `_srcText` и `_parsedText`. В `Convert()` через `DemoUtils.Do` выполнить последовательно `Id.Id.reset()`, разбор, вывод типов с `ProgramShouldNotReturnFunction`, K-нормализацию, Alpha-конверсию, тот же оптимизационный цикл из `KNorm.razor.cs`, затем `ClosureRepresentationConv.f` и вернуть `program.ToString()`.

- [ ] **Step 3: Реализовать разметку и навигацию**

Скопировать структуру KNorm: заголовок, локально отображаемая Mermaid-схема `Оптимизированное KNorm → ClosureRepresentation`, последовательные абзацы о `top_level_functions`, `free_vars`, `LetClosure`, `ApplyClosure` и `ApplyDirect`, существующий селектор примеров, одна кнопка `Преобразовать`, CodeMirror и `pre.border` для результата. Добавить `/ClosureConversion` в меню этапом 04 и перенумеровать интерпретатор как 05.

- [ ] **Step 4: Собрать проект и опубликовать Release**

Run: `dotnet publish MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release`

Expected: exit 0; результат в `MiniCamlFSharpPlayground/bin/Release/net8.0/publish/wwwroot`.

- [ ] **Step 5: Прогнать браузерные проверки**

На опубликованном приложении проверить заголовок, схему и переход из меню. Для примера 10 результат содержит `ApplyDirect`; для примера 14 — `LetClosure`, `ApplyClosure` и непустой `free_vars`. Редактор показывает CodeMirror с подсветкой. Пустой источник и `(let` показывают `Возникла ошибка`; повторный выбор примера 14 и запуск снова дают успешный результат. На desktop и mobile высоты `.cm-editor` и `pre.border` совпадают, длинный результат прокручивается. Ошибок браузера нет.

- [ ] **Step 6: Запустить существующие тесты и проверить рабочее дерево**

Run: `dotnet test MiniCamlFSharp.sln --configuration Release`

Expected: все существующие тесты проходят. Удалить временные результаты проверок; `git status --short` показывает только запланированные файлы и ранее существовавшие пользовательские изменения.
