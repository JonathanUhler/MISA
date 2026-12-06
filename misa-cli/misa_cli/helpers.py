from argparse import HelpFormatter
import os
import sys
from tempfile import TemporaryDirectory
import textwrap
from typing import Any
from misa_cli.tools import Tool, run_tool


class SmartHelpFormatter(HelpFormatter):

    def _fill_text(self, text: str, width: int, indent: int):
        lines: list = text.splitlines()
        wrapped: list = [
            textwrap.fill(line, width, initial_indent = indent, subsequent_indent = indent)
            for line in lines
        ]
        return "\n".join(wrapped)


def error(program: str, message: str) -> None:
    print(f"{program}: error: {message}")
    sys.exit(1)


def parse_int(value: Any) -> int:
    if (isinstance(value, int) and not isinstance(value, bool)):
        return value
    try:
        return int(str(value), 0)
    except ValueError as e:
        raise ValueError(f"'{value}' is not an integer") from e


def sort_paths(paths: list, extensions: set) -> (list, list):
    matches: list = []
    nonmatches: list = []

    for path in paths:
        extension: str = os.path.splitext(path)[1]
        if (extension.lower() in extensions):
            matches.append(path)
        else:
            nonmatches.append(path)

    return matches, nonmatches


def extract_archives(archive_paths: list, extract_dir: TemporaryDirectory) -> (bool, str):
    for archive_path in archive_paths:
        extracted, output = run_tool([Tool.AR, "x", archive_path, "-o", extract_dir.name])
        if (not extracted):
            return False, output
    return True, ""


def get_extn_bits(extensions: list) -> int:
    """
    Converts a list of extension names from the -e option to the integer value of the EXTNS register
    that enables those specific extensions.

    Args:
      extensions (list): List of string extension names from the -e option.

    Returns:
      int: EXTNS register value for the enabled extensions.
    """

    extn_bits: int = 0
    if ("dynamichw" in extensions):
        extn_bits |= 0x0001
    if ("syscall" in extensions):
        extn_bits |= 0x0002
    if ("privilege" in extensions):
        extn_bits |= 0x0004
    if ("interrupt" in extensions):
        extn_bits |= 0x0008
    return extn_bits
