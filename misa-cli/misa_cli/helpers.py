from argparse import Action, ArgumentParser, HelpFormatter, Namespace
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


class PrefixedBooleanOptionalAction(Action):

    def __init__(self, option_strings: list, dest: str, prefix: str, default: bool = None,
                 required: bool = False,
                 help: str = None) -> None:  # pylint:disable=redefined-builtin
        pairs: list = []
        for option in option_strings:
            if (not option.startswith(prefix)):
                raise ValueError(f"option '{option}' does not start with the prefix '{prefix}'")
            pairs += [option, f"{prefix}no-{option[len(prefix):]}"]
        super().__init__(pairs, dest, nargs = 0, default = default, required = required,
                         help = help)
        self.prefix = prefix


    def __call__(self, parser: ArgumentParser, namespace: Namespace, values: list,
                 option_string: str = None) -> None:
        setattr(namespace, self.dest, not option_string.startswith(f"{self.prefix}no-"))


    def format_usage(self) -> str:
        return " | ".join(self.option_strings)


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
