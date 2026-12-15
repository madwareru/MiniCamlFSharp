#!/usr/bin/env python3

import argparse
import os
import re
import tarfile
import tempfile
import urllib.request
from pathlib import Path
from typing import Optional

BDWGC_VERSION = "v8.2.12"
BDWGC_SHA = "b5cca9273d23c230fccf2323bdf94b2f0ed21cf5"
BDWGC_ARCHIVE_URL = f"https://github.com/bdwgc/bdwgc/archive/{BDWGC_SHA}.tar.gz"
OUTPUT_PATH = Path(__file__).resolve().parent.parent / "MiniCamlFSharpCore/Resources/GenC/bdwgc_bundle.inc"

_QUOTED_INCLUDE = re.compile(
    r'^[ \t]*#[ \t]*include[ \t]+"(?P<name>[^"\r\n]+)"[^\r\n]*(?P<newline>\r\n|\n|\r)?$'
)
_QUOTED_INCLUDE_START = re.compile(r'^[ \t]*#[ \t]*include[ \t]+"')
_IF_DIRECTIVE = re.compile(r'^[ \t]*#[ \t]*if(?:def|ndef)?[ \t]+([^\r\n]+)')
_IFNDEF_DIRECTIVE = re.compile(r'^[ \t]*#[ \t]*ifndef[ \t]+([A-Za-z_][A-Za-z0-9_]*)')
_ENDIF_DIRECTIVE = re.compile(r'^[ \t]*#[ \t]*endif\b')
_ALTERNATIVE_BRANCH_DIRECTIVE = re.compile(r'^[ \t]*#[ \t]*(?:else|elif)\b')
_UNDEF_DIRECTIVE = re.compile(r'^[ \t]*#[ \t]*undef[ \t]+([A-Za-z_][A-Za-z0-9_]*)')
_PRAGMA_ONCE = re.compile(r'^[ \t]*#[ \t]*pragma[ \t]+once\b')
_C_COMMENTS = re.compile(r"/\*.*?\*/|//[^\r\n]*", re.DOTALL)
_INCLUDE_GUARD_START = re.compile(
    r"\A\s*#[ \t]*ifndef[ \t]+([A-Za-z_][A-Za-z0-9_]*)[ \t]*(?:\r\n|\n|\r)"
    r"[ \t]*#[ \t]*define[ \t]+\1\b"
)


def _relative_name(path: Path, root: Path) -> str:
    return path.relative_to(root).as_posix()


def _find_include_guard(source: str) -> Optional[str]:
    cleaned = _C_COMMENTS.sub("", source)
    match = _INCLUDE_GUARD_START.match(cleaned)
    if match is None:
        return None

    depth = 0
    lines = cleaned.splitlines()
    for index, line in enumerate(lines):
        if _ALTERNATIVE_BRANCH_DIRECTIVE.match(line) and depth == 1:
            return None
        if _IF_DIRECTIVE.match(line):
            depth += 1
        elif _ENDIF_DIRECTIVE.match(line):
            depth -= 1
            if depth == 0:
                if "\n".join(lines[index + 1:]).strip():
                    return None
                return match.group(1)
    return None


def _resolve_include(name: str, including_file: Path, root: Path) -> Optional[Path]:
    include_path = Path(name)
    including_name = _relative_name(including_file, root)
    if include_path.is_absolute():
        raise ValueError(f"Абсолютный quoted-include {name!r} в {including_name}")

    for base in (including_file.parent, root / "include"):
        candidate = (base / include_path).resolve()
        try:
            candidate.relative_to(root)
        except ValueError:
            raise ValueError(f"Quoted-include {name!r} из {including_name} выходит за корень исходников") from None
        if candidate.is_file():
            return candidate

    return None


def _render_file(
    path: Path,
    root: Path,
    stack: list[Path],
    expanded_guarded: dict[Path, Optional[str]],
    invalidated_guards: set[str],
    is_unconditional: bool = True,
) -> str:
    if path in expanded_guarded:
        return ""
    if path in stack:
        cycle_start = stack.index(path)
        cycle = stack[cycle_start:] + [path]
        chain = " -> ".join(_relative_name(item, root) for item in cycle)
        raise ValueError(f"Цикл quoted-include: {chain}")
    if not path.is_file():
        raise ValueError(f"Не найден исходный файл {_relative_name(path, root)}")

    stack.append(path)
    try:
        with path.open("r", encoding="utf-8", newline="") as source:
            lines = source.readlines()
        include_guard = _find_include_guard("".join(lines))
        if include_guard:
            invalidated_guards.discard(include_guard)

        rendered = []
        conditions = []
        for line in lines:
            undef = _UNDEF_DIRECTIVE.match(line)
            if undef:
                guard = undef.group(1)
                invalidated_guards.add(guard)
                for expanded_path, expanded_guard in list(expanded_guarded.items()):
                    if expanded_guard == guard:
                        del expanded_guarded[expanded_path]
                rendered.append(line)
                continue

            if_directive = _IF_DIRECTIVE.match(line)
            if if_directive:
                condition = if_directive.group(1).strip()
                is_include_guard = bool(
                    not conditions and _IFNDEF_DIRECTIVE.match(line) and condition == include_guard
                )
                conditions.append((condition, is_include_guard))
                rendered.append(line)
                continue
            if _ENDIF_DIRECTIVE.match(line):
                if conditions:
                    conditions.pop()
                rendered.append(line)
                continue

            match = _QUOTED_INCLUDE.match(line)
            if match is None:
                if _QUOTED_INCLUDE_START.match(line):
                    raise ValueError(f"Некорректный quoted-include в {_relative_name(path, root)}: {line.rstrip()!r}")
                rendered.append(line)
                continue

            include_name = match.group("name")
            included = _resolve_include(include_name, path, root)
            if included is None:
                if any(not is_include_guard for _, is_include_guard in conditions):
                    rendered.append(line)
                    continue
                raise ValueError(f"Не найден quoted-include {include_name!r} из {_relative_name(path, root)}")
            include_is_unconditional = is_unconditional and all(
                is_include_guard for _, is_include_guard in conditions
            )
            included_text = _render_file(
                included,
                root,
                stack,
                expanded_guarded,
                invalidated_guards,
                include_is_unconditional,
            )
            newline = match.group("newline")
            if newline and not included_text.endswith(("\n", "\r")):
                included_text += newline
            rendered.append(included_text)
        if is_unconditional:
            if any(_PRAGMA_ONCE.match(line) for line in lines):
                expanded_guarded[path] = None
            elif include_guard and include_guard not in invalidated_guards:
                expanded_guarded[path] = include_guard
        return "".join(rendered)
    finally:
        stack.pop()


def build_bundle(extracted_root: Path) -> str:
    root = extracted_root.resolve()
    header = (
        "/* Автоматически сгенерировано tools/update_bdwgc_bundle.py. */\n"
        f"/* Boehm GC {BDWGC_VERSION}, commit {BDWGC_SHA}. */\n"
        f"/* Исходный архив: {BDWGC_ARCHIVE_URL} */\n"
    )
    expanded_guarded = {}
    invalidated_guards = set()
    gc_header = _render_file(root / "include/gc.h", root, [], expanded_guarded, invalidated_guards)
    gc_source = _render_file(root / "extra/gc.c", root, [], expanded_guarded, invalidated_guards)
    return header + gc_header + "\n" + gc_source


def _download_and_extract(temporary_directory: Path) -> Path:
    archive_path = temporary_directory / "bdwgc.tar.gz"
    with urllib.request.urlopen(BDWGC_ARCHIVE_URL) as response:
        archive_path.write_bytes(response.read())

    source_directory = temporary_directory / "source"
    source_directory.mkdir()
    source_root = source_directory.resolve()
    with tarfile.open(archive_path, "r:gz") as archive:
        for member in archive.getmembers():
            destination = (source_directory / member.name).resolve()
            try:
                destination.relative_to(source_root)
            except ValueError:
                raise ValueError(f"Небезопасный путь в архиве: {member.name}") from None
            if member.issym() or member.islnk():
                raise ValueError(f"Ссылки в архиве не поддерживаются: {member.name}")
        archive.extractall(source_directory)

    roots = list(source_directory.iterdir())
    if len(roots) != 1 or not roots[0].is_dir():
        raise ValueError("Архив Boehm GC должен содержать один корневой каталог")
    return roots[0]


def _write_atomic(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    descriptor, temporary_name = tempfile.mkstemp(prefix=path.name + ".", dir=path.parent)
    try:
        with os.fdopen(descriptor, "w", encoding="utf-8", newline="") as output:
            output.write(content)
        os.replace(temporary_name, path)
    except BaseException:
        try:
            os.unlink(temporary_name)
        except FileNotFoundError:
            pass
        raise


def main() -> int:
    parser = argparse.ArgumentParser(description="Обновляет однофайловый bundle Boehm GC")
    parser.add_argument("--check", action="store_true", help="проверить bundle без изменения файла")
    arguments = parser.parse_args()

    with tempfile.TemporaryDirectory() as directory:
        extracted_root = _download_and_extract(Path(directory))
        bundle = build_bundle(extracted_root)

    if arguments.check:
        try:
            existing = OUTPUT_PATH.read_text(encoding="utf-8")
        except FileNotFoundError:
            print(f"Bundle отсутствует: {OUTPUT_PATH}")
            return 1
        if existing != bundle:
            print(f"Bundle не совпадает с Boehm GC {BDWGC_VERSION}: {OUTPUT_PATH}")
            return 1
        print(f"Bundle воспроизводим: {OUTPUT_PATH}")
        return 0

    _write_atomic(OUTPUT_PATH, bundle)
    print(f"Bundle обновлён: {OUTPUT_PATH}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
