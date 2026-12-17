import re
import sys
from argparse import ArgumentParser, Namespace
from pathlib import Path


MANUAL_DIR: Path = Path(__file__).resolve().parent / "arch"
HARDWARE_CHAPTER: Path = MANUAL_DIR / "hardware.qmd"
SKIPPED_SECTIONS: frozenset = frozenset(("_hardware_spec.qmd",))

OVERVIEW_FILE: str = "docs/_info_overview.md"

INCLUDE: re.Pattern = re.compile(r"^\{\{<\s*include\s+(\S+)\s*>\}\}\s*$")
FENCE: str = "```"
TOP_HEADING: str = "# "
PROMOTABLE_HEADING: re.Pattern = re.compile(r"^##+ ")

FRONT_MATTER: str = """---
format:
  gfm:
    wrap: preserve
jupyter: python3
---"""


class AssemblyError(Exception):
    pass


def hardware_sections() -> list:
    sections: list = []
    for line in HARDWARE_CHAPTER.read_text().splitlines():
        include: re.Match = INCLUDE.match(line)
        if (include is not None and include.group(1) not in SKIPPED_SECTIONS):
            sections.append(MANUAL_DIR / include.group(1))
    return sections


def promote_headings(path: Path) -> str:
    lines: list = []
    in_code: bool = False
    for line in path.read_text().splitlines():
        if (line.startswith(FENCE)):
            in_code = not in_code
        elif (in_code):
            pass
        elif (INCLUDE.match(line) is not None):
            raise AssemblyError(f"{path}: nested includes are not supported: {line}")
        elif (line.startswith(TOP_HEADING)):
            raise AssemblyError(f"{path}: a top level heading cannot be promoted: {line}")
        elif (PROMOTABLE_HEADING.match(line) is not None):
            line = line[1:]
        lines.append(line)
    return "\n".join(lines).strip()


def assemble(tt_dir: Path) -> str:
    parts: list = [FRONT_MATTER, (tt_dir / OVERVIEW_FILE).read_text().strip()]
    for section in hardware_sections():
        parts.append(promote_headings(section))
    return "\n\n".join(parts) + "\n"


def main() -> int:
    parser: ArgumentParser = ArgumentParser(
        description = "Assembles the Quarto source of misa-tt's docs/info.md from the misa-tt "
                      "overview and the hardware chapter of the manual."
    )
    parser.add_argument("--tt-dir", type = Path, required = True, metavar = "<dir>",
                        help = "the misa-tt checkout")
    parser.add_argument("-o", "--output", type = Path, required = True, metavar = "<file>",
                        help = "the .qmd file to write")
    args: Namespace = parser.parse_args()

    try:
        text: str = assemble(args.tt_dir)
        args.output.parent.mkdir(parents = True, exist_ok = True)
        args.output.write_text(text)
    except (AssemblyError, OSError) as error:
        print(f"{parser.prog}: error: {error}", file = sys.stderr)
        return 1
    return 0


if (__name__ == "__main__"):
    sys.exit(main())
