"""List what the Cabal file on standard input needs from outside its package.

The dev shells of flake.nix depend on nothing else in that file, so CI keys its
toolchain images on this list.
"""

import re
import sys

DEPENDENCY_FIELDS = {
    "build-depends",
    "build-tool-depends",
    "build-tools",
    "extra-libraries",
    "pkgconfig-depends",
    "setup-depends",
}


def read_fields(package):
    """Return (name, value) for each field, joining its indented lines."""
    fields = []
    indent = None
    for line in package.splitlines():
        text = line.strip()
        if not text or text.startswith("--"):
            continue
        depth = len(line) - len(line.lstrip())
        if indent is not None and depth > indent:
            fields[-1][1].append(text)
        elif match := re.match(r"([\w-]+)\s*:(.*)", text):
            fields.append((match[1].lower(), [match[2]]))
            indent = depth
        else:
            indent = None
    return [(name, " ".join(parts)) for name, parts in fields]


def main():
    fields = read_fields(sys.stdin.read())
    package = next(value.strip() for name, value in fields if name == "name")
    dependencies = set()
    for name, value in fields:
        if name not in DEPENDENCY_FIELDS:
            continue
        for item in value.split(","):
            dependency = " ".join(item.split())
            if dependency and re.split(r"[\s:<>=^]", dependency)[0] != package:
                dependencies.add(f"{name} {dependency}")
    print("\n".join(sorted(dependencies)))


if __name__ == "__main__":
    main()
