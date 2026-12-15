import tempfile
import unittest
from pathlib import Path

from update_bdwgc_bundle import BDWGC_SHA, build_bundle


class BuildBundleTests(unittest.TestCase):
    def _write(self, root: Path, relative_path: str, content: str) -> None:
        path = root / relative_path
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")

    def test_inlines_quoted_includes_and_preserves_source_text(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                "#ifndef GC_H\n"
                "#define GC_H\n"
                "#include <stddef.h>\n"
                '#include "gc/gc_version.h"\n'
                "#if defined(GC_THREADS)\n"
                '#include "gc_thread.h"\n'
                "#endif\n"
                "#endif\n",
            )
            self._write(
                root,
                "include/gc/gc_version.h",
                "#ifndef GC_VERSION_H\n"
                "#define GC_VERSION_H\n"
                '#define GC_VERSION "fixture"\n'
                "#endif\n",
            )
            self._write(
                root,
                "include/gc_thread.h",
                "#define GC_THREADS_BODY 1\n",
            )
            self._write(
                root,
                "extra/gc.c",
                '#include "private/gc_priv.h"\n'
                "#include <stdlib.h>\n"
                "int gc_entry(void) { return GC_DETAIL; }\n",
            )
            self._write(
                root,
                "extra/private/gc_priv.h",
                "#ifndef GC_PRIV_H\n"
                "#define GC_PRIV_H\n"
                '#include "detail/config.h"\n'
                "#endif\n",
            )
            self._write(
                root,
                "extra/private/detail/config.h",
                "#define GC_DETAIL 42\n",
            )

            bundle = build_bundle(root)

            self.assertIn("v8.2.12", bundle)
            self.assertIn(BDWGC_SHA, bundle)
            self.assertEqual(bundle, build_bundle(root))
            self.assertIn("#include <stddef.h>\n", bundle)
            self.assertIn("#include <stdlib.h>\n", bundle)
            self.assertNotIn('#include "gc/gc_version.h"', bundle)
            self.assertNotIn('#include "detail/config.h"', bundle)
            self.assertIn("#if defined(GC_THREADS)\n", bundle)
            self.assertIn("#ifndef GC_H\n#define GC_H\n", bundle)
            self.assertIn("#ifndef GC_PRIV_H\n#define GC_PRIV_H\n", bundle)
            self.assertLess(bundle.index('#define GC_VERSION "fixture"'), bundle.index("#define GC_THREADS_BODY"))
            self.assertLess(bundle.index("#define GC_THREADS_BODY"), bundle.index("#define GC_DETAIL"))
            self.assertLess(bundle.index("#define GC_DETAIL"), bundle.index("int gc_entry(void)"))

    def test_include_cycle_reports_file_chain(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(root, "include/gc.h", '#include "cycle_b.h"\n')
            self._write(root, "include/cycle_b.h", '#include "gc.h"\n')
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            with self.assertRaises(ValueError) as error:
                build_bundle(root)

            message = str(error.exception)
            self.assertIn("цикл", message.lower())
            self.assertIn("include/gc.h", message)
            self.assertIn("include/cycle_b.h", message)
            self.assertIn("->", message)

    def test_repeated_guarded_and_pragma_once_headers_expand_once(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                '#include "guarded.h"\n'
                '#include "once.h"\n'
                '#include "guarded.h"\n'
                '#include "once.h"\n',
            )
            self._write(
                root,
                "include/guarded.h",
                "#ifndef GUARDED_H\n#define GUARDED_H\n#define GUARDED_VALUE 1\n#endif\n",
            )
            self._write(root, "include/once.h", "#pragma once\n#define ONCE_VALUE 1\n")
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(1, bundle.count("#define GUARDED_VALUE 1"))
            self.assertEqual(1, bundle.count("#define ONCE_VALUE 1"))

    def test_include_guard_with_top_level_else_preserves_repeated_branch(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(root, "include/gc.h", '#include "else.h"\n#include "else.h"\n')
            self._write(
                root,
                "include/else.h",
                "#ifndef ELSE_H\n"
                "#define ELSE_H\n"
                "#define FIRST_ELSE_BRANCH 1\n"
                "#else\n"
                "#define REPEATED_ELSE_BRANCH 1\n"
                "#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(2, bundle.count("#define REPEATED_ELSE_BRANCH 1"))

    def test_include_guard_with_top_level_elif_preserves_repeated_branch(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(root, "include/gc.h", '#include "elif.h"\n#include "elif.h"\n')
            self._write(
                root,
                "include/elif.h",
                "#ifndef ELIF_H\n"
                "#define ELIF_H\n"
                "#define FIRST_ELIF_BRANCH 1\n"
                "#elif 1\n"
                "#define REPEATED_ELIF_BRANCH 1\n"
                "#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(2, bundle.count("#define REPEATED_ELIF_BRANCH 1"))

    def test_guarded_header_in_false_first_branch_expands_again_unconditionally(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                "#if 0\n"
                '#include "guarded.h"\n'
                "#endif\n"
                '#include "guarded.h"\n'
                '#include "nested.h"\n'
                '#include "guarded.h"\n',
            )
            self._write(
                root,
                "include/guarded.h",
                "#ifndef GUARDED_H\n"
                "#define GUARDED_H\n"
                '#include "nested.h"\n'
                "#define ACTIVE_GUARDED_VALUE 1\n"
                "#endif\n",
            )
            self._write(
                root,
                "include/nested.h",
                "#ifndef NESTED_H\n#define NESTED_H\n#define ACTIVE_NESTED_VALUE 1\n#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(2, bundle.count("#define ACTIVE_GUARDED_VALUE 1"))
            self.assertEqual(2, bundle.count("#define ACTIVE_NESTED_VALUE 1"))

    def test_leading_conditional_with_trailing_content_is_not_include_guard(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                '#include "feature.h"\n#include "feature.h"\n',
            )
            self._write(
                root,
                "include/feature.h",
                "#ifndef FEATURE_OPTION\n"
                "#define FEATURE_OPTION\n"
                "#define FEATURE_VALUE 1\n"
                "#endif\n"
                "#define TRAILING_VALUE 1\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(2, bundle.count("#define FEATURE_VALUE 1"))
            self.assertEqual(2, bundle.count("#define TRAILING_VALUE 1"))

    def test_undef_include_guard_allows_header_to_expand_again(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                '#include "guarded.h"\n#undef GUARDED_H\n#include "guarded.h"\n',
            )
            self._write(
                root,
                "include/guarded.h",
                "#ifndef GUARDED_H\n#define GUARDED_H\n#define REDEFINED_VALUE 1\n#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(2, bundle.count("#define REDEFINED_VALUE 1"))

    def test_repeated_unguarded_include_is_preserved_in_conditional_branches(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                "#if defined(FIRST)\n"
                '#include "unguarded.h"\n'
                "#endif\n"
                "#if defined(SECOND)\n"
                '#include "unguarded.h"\n'
                "#endif\n",
            )
            self._write(
                root,
                "include/unguarded.h",
                "#define UNGUARDED_VALUE 1\n"
                "#ifndef UNGUARDED_OPTION\n"
                "#define UNGUARDED_OPTION 1\n"
                "#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertEqual(2, bundle.count("#define UNGUARDED_VALUE 1"))
            self.assertLess(bundle.index("#if defined(FIRST)"), bundle.index("#if defined(SECOND)"))

    def test_missing_conditional_config_include_is_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                "#ifndef GC_H\n"
                "#define GC_H\n"
                "#ifdef HAVE_CONFIG_H\n"
                '# include "config.h"\n'
                "#endif\n"
                "#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertIn('#ifdef HAVE_CONFIG_H\n# include "config.h"\n#endif\n', bundle)

    def test_missing_platform_conditional_include_is_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                "#ifndef GC_H\n"
                "#define GC_H\n"
                "#ifdef DJGPP\n"
                '# include "stubinfo.h"\n'
                "#endif\n"
                "#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            bundle = build_bundle(root)

            self.assertIn('#ifdef DJGPP\n# include "stubinfo.h"\n#endif\n', bundle)

    def test_missing_quoted_include_reports_include_and_including_file(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            self._write(
                root,
                "include/gc.h",
                "#ifndef GC_H\n#define GC_H\n#include \"missing.h\"\n#endif\n",
            )
            self._write(root, "extra/gc.c", "int gc_entry(void) { return 0; }\n")

            with self.assertRaises(ValueError) as error:
                build_bundle(root)

            message = str(error.exception)
            self.assertIn("include/gc.h", message)
            self.assertIn("missing.h", message)


if __name__ == "__main__":
    unittest.main()
