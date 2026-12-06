#!/usr/bin/python3


"""
The misa-db command prompt.

Author: Jonathan Uhler
"""


from argparse import ArgumentParser, Namespace
import cmd
import os
import readline
from tempfile import TemporaryDirectory
from typing import ClassVar
from misa_cli.helpers import get_extn_bits, SmartHelpFormatter
from misa_cli.misa_db.attachment import Attachments
from misa_cli.misa_db.callbacks import CommandCallbacks
from misa_cli.misa_db.command import Command
from misa_cli.misa_db.commands import COMMANDS
from misa_cli.misa_db.spec import Spec
from misa_cli.misa_db.state import State


class Shell(cmd.Cmd):

    PROGRAM: ClassVar[str] = "misa-db"
    HISTORY_FILE: ClassVar[str] = os.path.expanduser("~/.misa_history")
    HISTORY_LENGTH: ClassVar[int] = 1000

    intro: str = "misa-spec interactive debugger. Type 'help' for commands, 'quit' to exit."
    prompt: str = f"({PROGRAM}) "
    identchars: str = cmd.IDENTCHARS + "-"


    do_EOF = CommandCallbacks.callback_quit


    def do_help(self, arg_str: str) -> None:
        """help [command [subcommand...]] -- Describe a command or list all commands."""
        tokens: list = arg_str.split()
        if (len(tokens) == 0):
            super().do_help("")
            return

        command: Command | None = Command.resolve(COMMANDS, tokens)
        if (command is None):
            self.stdout.write(f"Undefined command `{' '.join(tokens)}'\n")
            return
        command.print_help(self)


    def complete_help(self, text: str, line: str, begidx: int, _endidx: int) -> list:
        return Command.complete(COMMANDS, line[:begidx].split()[1:], text)


    def print_topics(self, header, cmds, _unused1, _unused2):
        if (not cmds or "undocumented" in header.lower()):
            return

        self.stdout.write(f"{header}\n")
        self.stdout.write("=" * len(header) + "\n")
        for command in COMMANDS:
            self.stdout.write(f"  \033[1m{command.name}\033[0m -- {command.short_desc}\n")
        self.stdout.write("\n")


    def cmdloop(self, intro: str = None):
        self.stdout.write(f"{self.intro}\n")
        while True:
            try:
                super().cmdloop(intro = "")
                break
            except KeyboardInterrupt:
                self.stdout.write("^C\n")


    def __init__(self, binary_file: str | None = None, memmap_file: str | None = None,
                 extns: int = 0x0000) -> None:
        super().__init__()
        self.workdir: TemporaryDirectory = TemporaryDirectory(prefix = f"{self.PROGRAM}-")

        self.state: State = State()
        self.state.special.extns = extns

        self.symbols: dict = {}
        self.breakpoints: set = set()
        self.last_sym_file: str | None = None
        self.modules: dict = {}
        self.attachments: Attachments = Attachments()

        if (binary_file is None):
            started, output = Spec.restart(self, memmap_file)
        else:
            started, output = Spec.load(self, binary_file, 0x0000, memmap_file)
        if (not started):
            self.stdout.write(f"{output}\n")

        self.load_history()


    def load_history(self) -> None:
        try:
            readline.read_history_file(self.HISTORY_FILE)
        except FileNotFoundError:
            pass
        readline.set_history_length(self.HISTORY_LENGTH)


    def save_history(self) -> None:
        readline.write_history_file(self.HISTORY_FILE)


Command.register(COMMANDS, Shell)


def main() -> None:
    parser: ArgumentParser = ArgumentParser(
        prog = Shell.PROGRAM,
        formatter_class = SmartHelpFormatter,
        description = "misa-spec interactive debugger"
    )
    parser.add_argument("-e", "--extension", nargs = "*", metavar = "<extension>", default = [],
                        choices = {"dynamichw", "syscall", "privilege", "interrupt"},
                        help = "enable architecture extension <extension> in the simulator")
    parser.add_argument("-M", "--memmap", metavar = "<memmap>",
                        help = "provide the memory described by the memory map file <memmap>")
    parser.add_argument("binary", nargs = "?", help = "Binary image to load at startup")
    args: Namespace = parser.parse_args()

    shell: Shell = Shell(args.binary, args.memmap, get_extn_bits(args.extension))
    shell.cmdloop()


if (__name__ == "__main__"):
    main()
