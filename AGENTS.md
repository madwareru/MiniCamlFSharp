# AGENTS.md

## Обзор проекта

MiniCamlFSharp — учебный компилятор статически типизированного функционального языка с синтаксисом на основе S-выражений. Проект написан преимущественно на F# и вдохновлён MinCaml на OCaml. Вместо генерации ассемблера используются backend'ы для C и C#. Для нескольких промежуточных представлений также реализованы детерминированные интерпретаторы, позволяющие проверять сохранение семантики между проходами.

В решении три проекта:

- `MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj` — библиотека компилятора и весь набор тестов NUnit.
- `MiniCamlFSharp.fsproj` — небольшой консольный frontend компилятора; точка входа находится в `Program.fs`.
- `MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj` — интерактивная песочница на Blazor WebAssembly, использующая ту же Core-библиотеку в браузере.

Реализованы генераторы C и C#. JavaScript и .NET IL упомянуты в README и на схеме компилятора как планируемые направления, соответствующих backend'ов в коде нет.

Основная документация, комментарии и пользовательский интерфейс написаны на русском языке. Подробное описание устройства проекта также доступно по ссылке на DeepWiki из `README.md`; история изменений ведётся в `CHANGES.md`.

## Технологии и конфигурация

- Все проекты используют `net8.0`; версия SDK не закреплена через `global.json`.
- F#-код Core находится в пространстве имён `mini_caml_fsharp_core`, корневой CLI — в `mini_caml_fsharp`, а C#-код песочницы — в `MiniCamlFSharpPlayground`.
- Core и корневой CLI используют NUnit 3.14, NUnit3TestAdapter, Microsoft.NET.Test.Sdk и coverlet.collector. Оба проекта помечены `IsTestProject=true`, но тесты фактически находятся только в Core.
- Песочница использует `Microsoft.NET.Sdk.BlazorWebAssembly`, Blazor WebAssembly 8.0 и `Blazorade.Mermaid` для схемы проходов на главной странице. В C# включены nullable reference types и implicit usings.
- `MiniCamlFSharp.sln` объединяет все три проекта.
- `MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj` явно перечисляет все `.fs`-файлы и встроенные ресурсы. Порядок `Compile Include` задаёт порядок компиляции F# и должен учитывать зависимости между модулями.
- `MiniCamlFSharpPlayground/Properties/launchSettings.json` содержит профили HTTP, HTTPS и IIS Express. Локальные адреса профиля Project: `http://localhost:5067` и `https://localhost:7048`.
- `.fantomasignore` исключает файлы `*Tests*.fs` из форматирования Fantomas. Локального tool manifest и `.editorconfig` в репозитории нет.

## Сборка, запуск и тестирование

Команды выполняются из корня репозитория.

### Восстановление и сборка

```bash
dotnet restore MiniCamlFSharp.sln
dotnet build MiniCamlFSharp.sln --configuration Release
```

Для полного набора тестов дополнительно нужен C-компилятор:

- на macOS и Linux тесты вызывают `cc`;
- на Windows — `cl`, который должен быть доступен в `PATH`, например из Developer Command Prompt для Visual Studio.

### Тесты

```bash
# Все тесты решения
dotnet test MiniCamlFSharp.sln --configuration Release

# Непосредственно проект, содержащий тесты
dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --configuration Release

# Только один проход или семейство тестов
dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --filter "FullyQualifiedName~AlphaConvTests"

# Без относительно долгих интеграционных тестов кодогенерации
dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --filter "FullyQualifiedName!~CodeGenTests"
```

Сейчас обнаруживается 19 тестов NUnit. Многие из них прогоняют большие таблицы входных примеров внутри одного метода. Сообщение VSTest об отсутствии тестов в корневом `MiniCamlFSharp.dll` при запуске через solution ожидаемо.

Интеграционные `testGenC` и `testGenCSharp` из `MiniCamlFSharpCore/CodeGenTests.fs` для каждого примера генерируют код, компилируют его, запускают получившуюся программу и сравнивают stdout с эталоном. Временные исходники, проекты и исполняемые файлы создаются под `MiniCamlFSharpCore/bin/<Configuration>/net8.0/GenCTests` и `GenCSharpTests`.

### Boehm GC в C runtime

C backend использует bundled Boehm GC 8.2.12 для автоматического освобождения недостижимой памяти. `MiniCamlFSharpCore/Resources/GenC/bdwgc_bundle.inc` — автоматически сгенерированный однофайловый bundle с исходниками `include/gc.h` и `extra/gc.c`, в котором рекурсивно раскрыты quoted-include. Он подключён как embedded resource и включается в каждый сгенерированный C-файл, поэтому обычным `CodeGenTests` по-прежнему нужен только C-компилятор; отдельно устанавливать Boehm GC не требуется.

Для обновления bundle из зафиксированного upstream-архива и проверки его воспроизводимости без изменения файла выполняются команды:

```bash
python3 tools/update_bdwgc_bundle.py
python3 tools/update_bdwgc_bundle.py --check
```

Обе команды скачивают pinned-архив Boehm GC и требуют доступа к сети. Тесты самого bundler'а запускаются командой `python3 -m unittest discover -s tools -p 'test_*.py' -v`.

### CLI компилятора

C — target по умолчанию:

```bash
dotnet run --project MiniCamlFSharp.fsproj --configuration Release -- \
  /source-file:MiniCamlFSharpCore/Resources/CodeGenTests/tst1.sexpr \
  /build-dir:mini_caml_fsharp_build
```

Генерация C#:

```bash
dotnet run --project MiniCamlFSharp.fsproj --configuration Release -- \
  /target:CSharp \
  /source-file:MiniCamlFSharpCore/Resources/CodeGenTests/tst1.sexpr \
  /build-dir:mini_caml_fsharp_build
```

Поддерживаются только перечисленные аргументы: `/target:CSharp`, `/source-file:<путь>` и `/build-dir:<путь>`. Исходный файл обязан иметь расширение `.sexpr`. Если `/build-dir` не задан, используется `mini_caml_fsharp_build` относительно текущего каталога.

Для C создаётся `<имя-исходника>.c`. Для C# создаются `<имя-исходника>.csproj` и `Program.cs`; имя исходника без расширения становится namespace проекта. CLI генерирует исходный код, но сам его не компилирует и не запускает.

### Песочница

```bash
dotnet run --project MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj
```

Страницы позволяют разбирать и токенизировать S-выражения, строить AST, выводить типы, последовательно применять проходы KNorm и запускать интерпретатор K-нормальной формы. Демонстрационные программы находятся в `MiniCamlFSharpPlayground/DemoProgramProvider.cs`.

### Публикация

```bash
dotnet publish MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release
```

Результат standalone Blazor WebAssembly находится в `MiniCamlFSharpPlayground/bin/Release/net8.0/publish/wwwroot` и предназначен для размещения на статическом HTTP-хостинге. При публикации SDK может рекомендовать workload `wasm-tools` для дополнительной оптимизации сборок. В репозитории нет CI-конфигурации, Dockerfile или отдельных скриптов автоматического развёртывания.

## Архитектура компилятора

Общий backend-путь собран в `MiniCamlFSharpCore/GenShared.fs`:

```text
текст
  → SExpr.parse
  → Parsing.f / Syntax AST
  → Typing.f
  → KNormalisation.f / KNorm
  → AlphaConv.f
  → цикл BetaReduction → Assoc → Inlining → ConstFolding
       → Elimination → CommonSubElim → Elimination
  → ClosureRepresentationConv.f
  → CmmConv.f
  → GenC.f или GenCSharp.f
```

Цикл оптимизаций останавливается при достижении неподвижной точки либо по лимиту итераций. CLI использует порог встраивания 16, лимит 100 и правило `ProgramShouldReturnUnit`. `GenShared.pre_gen` сбрасывает глобальный генератор идентификаторов перед каждой компиляцией.

Основные группы модулей:

- `Document.fs`, `ParserCombinators.fs`, `SExpr.fs` — представление исходного документа, диагностика позиций, комбинаторы парсеров, лексер и разбор S-выражений.
- `Syntax.fs`, `Type.fs`, `Id.fs`, `Parsing.fs`, `Typing.fs` — AST, типы, генерация имён, разбор AST из S-выражения, унификация и вывод типов. Встроенные функции описаны в `Typing.ext_env`.
- `M.fs` и `S.fs` — используемые компилятором отображения и множества.
- `KNorm.fs`, `KNormalisation.fs` — K-нормальное представление и переход к нему. На этом этапе булевы значения представляются целыми числами, а сложные операции разбиваются на простые связывания.
- `AlphaConv.fs`, `BetaReduction.fs`, `Assoc.fs`, `Inlining.fs`, `ConstFolding.fs`, `Elimination.fs`, `CommonSubElim.fs` — отдельные middle-end проходы.
- `KNormInterpreter.fs`, `ClosureRepresentationInterpreter.fs`, `CmmInterpreter.fs`, `InterpreterShared.fs` — интерпретаторы соответствующих представлений и общая модель значений.
- `ClosureRepresentation.fs`, `ClosureRepresentationConv.fs` — преобразование замыканий и lambda lifting.
- `Cmm.fs`, `CmmConv.fs` — императивное Cmm-представление из блоков, присваиваний, ветвлений и возвратов.
- `GenShared.fs`, `GenC.fs`, `GenCSharp.fs` — общая подготовка backend'ов, санитаризация имён и генерация C/C#.
- `Resources/GenC` и `Resources/GenCSharp` — встроенные prelude/epilogue и шаблоны проектов. Они содержат runtime-поддержку значений, памяти, кортежей, массивов, замыканий, сравнений и встроенных функций. Загрузка выполняется через `ResourceUtility.fs` по имени manifest resource.

Песочница организована как Razor-компоненты с code-behind: разметка в `Pages/*.razor`, вызовы F# API в `Pages/*.razor.cs`. `DemoUtils.Do` перехватывает исключения и показывает сообщение пользователю. Вычисления выполняются в браузере; серверной компиляции или исполнения пользовательских программ нет.

При добавлении или изменении встроенной функции проверьте все связанные реализации: типовое окружение, K-нормализацию, три интерпретатора и runtime-шаблоны обоих генераторов.

## Соглашения по коду

- Для документации, комментариев и пользовательских сообщений используйте русский язык, сохраняя существующий стиль проекта.
- F#-файлы и модули именуются в `PascalCase`; функции, поля записей и многие локальные значения — в `snake_case`. Варианты discriminated unions и типы используют `PascalCase`.
- Структура модулей обычно состоит из внешнего `module mini_caml_fsharp_core.<File>` и вложенного одноимённого модуля с функциями. При добавлении кода следуйте этому шаблону соседних файлов.
- C# использует стандартные `PascalCase` для типов и методов и `_camelCase` для приватных полей Razor code-behind.
- Сохраняйте явный порядок файлов в `.fsproj`. Новый тестовый файл нужно добавить после всех модулей, от которых он зависит.
- Не выполняйте без необходимости массовое форматирование: тестовые файлы намеренно исключены через `.fantomasignore`.
- Каталоги `bin` и `obj`, включая созданные тестами артефакты, игнорируются Git и не должны добавляться в изменения.

## Стратегия тестирования

- Тесты размещаются рядом с кодом в `MiniCamlFSharpCore/*Tests.fs` и используют функции с атрибутом `[<Test>]`, без отдельного тестового проекта или fixture-классов.
- Для изменения отдельного прохода дополняйте соответствующий файл: например, `AlphaConvTests.fs`, `TypingTests.fs`, `KOptimizationTests.fs` или `CmmConvTests.fs`.
- Тесты преобразований обычно сравнивают структурное AST/IR с ожидаемым значением. `InterpreterTests.fs` прогоняет одни и те же программы через интерпретаторы KNorm, ClosureRepresentation и Cmm.
- Вызывайте `Id.reset ()` перед независимой компиляцией примера. Имена содержат значения глобального счётчика, поэтому без сброса структурные ожидания становятся нестабильными.
- Примеры кодогенерации и эталонный stdout хранятся в `MiniCamlFSharpCore/Resources/CodeGenTests`. Новый ресурс нужно явно добавить как `EmbeddedResource` в Core `.fsproj`, а имя примера — в списки обоих тестов в `CodeGenTests.fs`.
- Тесты сравнивают stdout точно, включая переводы строк. Для PPM-примера эталон хранится в отдельном `.ppm`-ресурсе.
- Автоматизированных UI-тестов песочницы нет. После изменения страниц проверяйте сборку и соответствующий сценарий через локальный `dotnet run`.

## Безопасность и границы выполнения

- `CodeGenTests` компилируют и запускают программы, полученные из встроенных `.sexpr`-ресурсов. Изменение такого ресурса фактически изменяет код, который будет исполнен на машине разработчика при полном `dotnet test`; проверяйте эти входы до запуска тестов.
- CLI читает локальный исходник и записывает сгенерированные файлы в указанный каталог, но не исполняет результат.
- Песочница обрабатывает ввод локально в WebAssembly и не предоставляет серверных API, аутентификации или хранилища секретов.
