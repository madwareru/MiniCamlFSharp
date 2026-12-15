# Boehm GC C Runtime Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Встроить Boehm GC в каждый сгенерированный C-файл и освобождать недостижимые векторы во время работы программы.

**Architecture:** Python-скрипт раскрывает `extra/gc.c` из зафиксированного upstream в воспроизводимый `bdwgc_bundle.inc`. Core встраивает bundle как manifest resource и добавляет его к существующему однофайловому результату `GenC.f`; runtime использует `GC_malloc` и `GC_INIT`.

**Tech Stack:** Boehm GC 8.2.12, C, F#/.NET 8, NUnit, Python 3 stdlib, Blazor WebAssembly для smoke-проверки.

**Spec:** `docs/superpowers/specs/2026-12-15-boehm-gc-c-runtime-design.md`

## Global Constraints

- Upstream: Boehm GC `v8.2.12`, tag object `b5cca9273d23c230fccf2323bdf94b2f0ed21cf5`.
- Результат — один self-contained `.c`; существующие команды `cc <file> -O3 -o <exe>` и `cl /O2 /Fe:<exe> <file>` сохраняются.
- Однопоточный GC без thread-макросов, финализаторов и явного `GC_free` в runtime.
- Обычная .NET-сборка не скачивает файлы и не запускает Python; bundler использует только Python stdlib.
- Все существующие stdout-эталоны и поведение C# backend сохраняются.
- Upstream copyright и LICENSE сохраняются; новые комментарии и документация — на русском.
- Коммиты создаются только по отдельному запросу пользователя.

## Review Focus

- Условные и повторные includes Boehm GC должны сохранять семантику — fixture-тесты в Task 1 и компиляция в Task 2.
- Живые вложенные векторы не должны быть собраны — C harness в Task 2 проверяет их после `GC_gcollect`.
- Обновление bundle должно быть детерминированным — `--check` в Task 1 повторно создаёт и сравнивает файл.
- Существующие программы не должны изменить stdout — полный `testGenC` в Task 3.
- Большой self-contained текст не должен ломать песочницу — выбор всех примеров и генерация двух в Task 3.

---

### Task 1: Воспроизводимый Boehm GC bundle

**Files:**
- Create: `tools/update_bdwgc_bundle.py`
- Create: `tools/test_update_bdwgc_bundle.py`
- Create: `MiniCamlFSharpCore/Resources/GenC/bdwgc_bundle.inc` (generated)
- Create: `THIRD-PARTY-NOTICES.txt`

**Interfaces:**
- Consumes: архив `https://github.com/bdwgc/bdwgc/archive/b5cca9273d23c230fccf2323bdf94b2f0ed21cf5.tar.gz` и upstream `extra/gc.c`.
- Produces: `build_bundle(extracted_root: pathlib.Path) -> str`; CLI `python3 tools/update_bdwgc_bundle.py [--check]`; resource `MiniCamlFSharpCore/Resources/GenC/bdwgc_bundle.inc`.

- [ ] **Step 1: Написать failing stdlib unittest для bundler'а**

В `tools/test_update_bdwgc_bundle.py` использовать `unittest` и `tempfile.TemporaryDirectory`. Проверить реальную функцию `build_bundle` на fixture:
- вложенный quoted-include раскрывается относительно включающего файла, `gc/...` — относительно `include`;
- angle-include остаётся без изменений;
- условные `#if/#endif`, include guards и порядок текста сохраняются;
- include cycle даёт понятный `ValueError` с цепочкой файлов;
- два вызова на одном дереве возвращают идентичный текст;
- header содержит `v8.2.12` и SHA из Global Constraints.

- [ ] **Step 2: Запустить тест и подтвердить RED**

Run: `python3 -m unittest discover -s tools -p 'test_*.py' -v`
Expected: FAIL из-за отсутствующего `tools/update_bdwgc_bundle.py`.

- [ ] **Step 3: Реализовать bundler и генерацию**

`build_bundle` рекурсивно заменяет только quoted-includes, разрешает пути сначала относительно текущего файла, затем относительно `include`, сохраняет все остальные строки и обнаруживает cycles. Точки входа — `include/gc.h`, затем `extra/gc.c`. CLI скачивает pinned-архив во временный каталог, атомарно записывает `bdwgc_bundle.inc`; `--check` строит текст заново, сравнивает с существующим и возвращает ненулевой код при расхождении.

Добавить upstream Boehm GC MIT-style LICENSE, версию и SHA в `THIRD-PARTY-NOTICES.txt`; полные copyright-строки исходников сохранить в bundle.

- [ ] **Step 4: Проверить unit-тесты и воспроизводимость**

Run: `python3 -m unittest discover -s tools -p 'test_*.py' -v && python3 tools/update_bdwgc_bundle.py && python3 tools/update_bdwgc_bundle.py --check`
Expected: unit-тесты PASS; bundle создан; `--check` сообщает об идентичности и завершается кодом 0.

### Task 2: Интеграция GC и проверка освобождения памяти

**Files:**
- Modify: `MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj`
- Modify: `MiniCamlFSharpCore/GenC.fs`
- Modify: `MiniCamlFSharpCore/Resources/GenC/std_prelude.txt`
- Modify: `MiniCamlFSharpCore/Resources/GenC/std_epilogue.txt`
- Modify: `MiniCamlFSharpCore/CodeGenTests.fs`

**Interfaces:**
- Consumes: `GenC.bdwgc_bundle.inc` из Task 1, существующие `GenShared.pre_gen`, `executeShellCommand`.
- Produces: результат `GenC.f` с реализацией GC, `GC_malloc` в `min_caml_alloc_vector`, `GC_INIT()` в `main`; NUnit `testBoehmGcReclaimsUnreachableVectors`.

- [ ] **Step 1: Написать failing NUnit heap-тест**

Добавить `[<Test>] testBoehmGcReclaimsUnreachableVectors` рядом с `testGenC`. Сгенерировать C для `CodeGenTests.tst1.sexpr` с настройками 16/100/`ProgramShouldReturnUnit`. Сначала `StringAssert.Contains("GC_malloc(", generated)` и `StringAssert.Contains("GC_INIT();", generated)`: на старом runtime тест падает здесь.

Затем записать generated C и harness рядом в `GenCTests`. Harness через `#define main min_caml_generated_main` включает generated `.c`, создаёт живой вектор с четырьмя вложенными векторами по 256 элементов, затем 20 000 раз создаёт недостижимый вектор по 1024 элемента. Каждые 1000 итераций и в конце harness вызывает `GC_gcollect()`. После финальной сборки проверяет `tag` и `length` всех живых вложенных векторов и требует `GC_get_heap_size() <= heap_before + 64 * 1024 * 1024`. Скомпилировать и запустить harness существующим platform-specific вызовом из `testGenC`; ожидать exit code 0.

- [ ] **Step 2: Запустить только heap-тест и подтвердить RED**

Run: `dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --configuration Release --filter "FullyQualifiedName~testBoehmGcReclaimsUnreachableVectors"`
Expected: FAIL на отсутствии `GC_malloc(` в generated C.

- [ ] **Step 3: Подключить bundle к генератору и runtime**

Добавить `Resources\GenC\bdwgc_bundle.inc` в `EmbeddedResource`. В `GenC.fs` прочитать его один раз как `GenC.bdwgc_bundle.inc` и инициализировать `text` конкатенацией bundle и `std_prelude`.

В `min_caml_alloc_vector` заменить только `malloc` на `GC_malloc`, сохранив размер, null-check и инициализацию. В начало `main` добавить `GC_INIT();`.

- [ ] **Step 4: Проверить heap-тест и существующий C smoke**

Run: `dotnet test MiniCamlFSharpCore/MiniCamlFSharpCore.fsproj --configuration Release --filter "FullyQualifiedName~testBoehmGcReclaimsUnreachableVectors|FullyQualifiedName=mini_caml_fsharp_core.CodeGenTests.testGenC"`
Expected: heap-тест PASS с exit code 0; все 15 существующих C-программ компилируются и сохраняют stdout.

### Task 3: Полная проверка и документация

**Files:**
- Modify: `AGENTS.md`
- Modify: `CHANGES.md`
- Verify: все файлы Tasks 1–2 и песочница

**Interfaces:**
- Consumes: полный GC runtime из Task 2.
- Produces: актуальная документация и подтверждённый пользовательский сценарий.

- [ ] **Step 1: Обновить документацию**

В `AGENTS.md` указать bundled Boehm GC 8.2.12 в C runtime, назначение `bdwgc_bundle.inc` и команды его обновления/проверки. В `CHANGES.md` добавить запись о сборке мусора в C backend. Проверить, что документация по-прежнему требует только C compiler для обычных CodeGenTests.

- [ ] **Step 2: Запустить сборку и все тесты решения**

Run: `python3 -m unittest discover -s tools -p 'test_*.py' -v && python3 tools/update_bdwgc_bundle.py --check && dotnet build MiniCamlFSharp.sln --configuration Release && dotnet test MiniCamlFSharp.sln --configuration Release`
Expected: bundler PASS и идентичен; сборка 0 errors; все 19 NUnit-тестов Core PASS. Ожидаемое сообщение VSTest об отсутствии тестов в корневом `MiniCamlFSharp.dll` остаётся допустимым.

- [ ] **Step 3: Проверить песочницу реальными вызовами**

Run: `dotnet run --project MiniCamlFSharpPlayground/MiniCamlFSharpPlayground.csproj --configuration Release`
В Chromium открыть `/CCodeGeneration`: выбрать каждый из 15 примеров и проверить непустой исходник. Для `tst1` и `mandelbrot_colored` выполнить генерацию, дождаться `GC_INIT`, `GC_malloc` и `min_caml_entry_point`; повторить генерацию `tst1`, проверить отсутствие browser page errors и работоспособность прокрутки большого текста.

- [ ] **Step 4: Зафиксировать границы проверки**

Записать фактические версии macOS и `cc`. Linux и Windows пометить как непроверенные, если соответствующие среды недоступны; не выдавать кроссплатформенность за подтверждённую без запусков.
