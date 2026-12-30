"""Test which edits to a Cabal file make CI build its toolchain images again."""

import subprocess
import sys
import unittest
from pathlib import Path

SCRIPT = Path(__file__).with_name("dependencies.py")
PACKAGE = """\
cabal-version: 3.0
name:          demo
extra-source-files:
  README.md

library
  exposed-modules:
    Demo
  build-depends:
    base >=4.20 && <4.21,
    text >=2.1

executable tool
  main-is:            Main.hs
  build-tool-depends: demo:gen
  build-depends:      base >=4.20 && <4.21, demo, demo:internal
"""


def dependencies(package):
    return subprocess.run(
        [sys.executable, "-B", str(SCRIPT)],
        input=package,
        stdout=subprocess.PIPE,
        text=True,
        check=True,
    ).stdout


class DependenciesTest(unittest.TestCase):
    def edit(self, old, new):
        self.assertIn(old, PACKAGE)
        return dependencies(PACKAGE.replace(old, new, 1))

    def test_lists_each_external_dependency_once(self):
        self.assertEqual(
            dependencies(PACKAGE),
            "build-depends base >=4.20 && <4.21\nbuild-depends text >=2.1\n",
        )

    def test_ignores_modules_and_files(self):
        self.assertEqual(self.edit("    Demo\n", "    Demo\n    Demo.New\n"), dependencies(PACKAGE))
        self.assertEqual(self.edit("  README.md\n", "  README.md\n  NEWS.md\n"), dependencies(PACKAGE))

    def test_ignores_a_component_with_known_dependencies(self):
        component = "\nexecutable new\n  main-is: New.hs\n  build-depends: text >=2.1\n"
        self.assertEqual(dependencies(PACKAGE + component), dependencies(PACKAGE))

    def test_ignores_layout_and_comments(self):
        self.assertEqual(
            self.edit("    text >=2.1\n", "\n    -- why\n      text   >=2.1\n"),
            dependencies(PACKAGE),
        )

    def test_sees_a_new_dependency(self):
        self.assertIn("build-depends aeson\n", self.edit("    text >=2.1\n", "    text >=2.1,\n    aeson\n"))

    def test_sees_a_changed_bound(self):
        self.assertIn("build-depends text >=2.2\n", self.edit("text >=2.1", "text >=2.2"))

    def test_sees_tools_and_system_libraries(self):
        output = dependencies(
            PACKAGE
            + "  Build-Tool-Depends: hspec-discover:hspec-discover\n"
            + "  pkgconfig-depends: pixman-1\n"
            + "  extra-libraries: z\n"
        )
        self.assertIn("build-tool-depends hspec-discover:hspec-discover\n", output)
        self.assertIn("pkgconfig-depends pixman-1\n", output)
        self.assertIn("extra-libraries z\n", output)

    def test_reads_the_real_package(self):
        output = dependencies((Path(__file__).parents[3] / "seki.cabal").read_text())
        self.assertIn("build-depends aeson ", output)
        self.assertIn("build-depends tasty ", output)
        self.assertNotIn("seki", output)


if __name__ == "__main__":
    unittest.main()
