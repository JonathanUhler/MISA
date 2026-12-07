#!/usr/bin/python3


"""
The command tree of the shell.

Command.register turns each entry of the tree into the do_* and complete_* methods cmd.Cmd looks
for, including one pair per alias. CommandTypes holds the checkers a command names in its
arg_types, which turn a token of the command line into a value for its callback.

Author: Jonathan Uhler
"""


from dataclasses import dataclass, field
from typing import Any, Callable, TYPE_CHECKING
from misa_cli.helpers import SmartHelpFormatter
from misa_cli.misa_db.pyfunc import PyFunction

if (TYPE_CHECKING):
    from misa_cli.misa_db.shell import Shell


@dataclass
class Command:
    name: str
    callback: Callable
    usage: str
    short_desc: str
    long_desc: str = field(default_factory = str)
    aliases: list = field(default_factory = list)
    arg_types: list = field(default_factory = list)
    last_optional: bool = field(default = False)
    last_default: Any = field(default = None)
    subcommands: list = field(default_factory = list)


    @staticmethod
    def resolve(commands: list, tokens: list) -> "Command | None":
        if (len(tokens) == 0):
            return None

        command: Command | None = next(
            (c for c in commands if tokens[0] == c.name or tokens[0] in c.aliases),
            None
        )
        if (command is None or len(tokens) == 1):
            return command
        return Command.resolve(command.subcommands, tokens[1:])


    @staticmethod
    def complete(commands: list, tokens: list, text: str) -> list:
        level: list = commands
        if (len(tokens) > 0):
            command: Command | None = Command.resolve(commands, tokens)
            if (command is None):
                return []
            level = command.subcommands
        return [c.name for c in level if c.name.startswith(text)]


    @staticmethod
    def register(commands: list, cls: type) -> None:
        Command._check_names(commands)

        for command in commands:
            def make_do(c: Command) -> Callable:
                def do_fn(self, arg_str: str) -> Any:
                    return c.dispatch(self, arg_str)
                do_fn.__doc__ = f"{c.usage} -- {c.short_desc}"
                do_fn.__name__ = f"do_{c.name}"
                return do_fn

            def make_complete(c: Command) -> Callable:
                def complete_fn(self, text: str, line: str, begidx: int, _endidx: int) -> list:
                    return Command.complete(c.subcommands, line[:begidx].split()[1:], text)
                complete_fn.__name__ = f"complete_{c.name}"
                return complete_fn

            do_method: Callable = make_do(command)
            complete_method: Callable = make_complete(command)
            for name in [command.name] + command.aliases:
                setattr(cls, f"do_{name}", do_method)
                setattr(cls, f"complete_{name}", complete_method)


    @staticmethod
    def _check_names(commands: list, prefix: str = "") -> None:
        seen: set = set()
        for command in commands:
            for name in [command.name] + command.aliases:
                if (name in seen):
                    raise ValueError(f"Duplicate command name `{prefix}{name}'")
                seen.add(name)
            Command._check_names(command.subcommands, prefix = f"{prefix}{command.name} ")


    def dispatch(self, shell: "Shell", arg_str: str) -> Any:
        if (len(self.subcommands) > 0):
            tokens: list = arg_str.split(maxsplit = 1)
            sub: Command | None = Command.resolve(self.subcommands, tokens[:1])
            if (sub is None):
                if (len(tokens) == 0):
                    shell.stdout.write(f"`{self.name}' requires a subcommand\n")
                else:
                    shell.stdout.write(f"Undefined {self.name} subcommand `{tokens[0]}'\n")
                shell.stdout.write(f"Usage: {self.usage}\n")
                return None
            return sub.dispatch(shell, tokens[1] if len(tokens) > 1 else "")

        parsed, args = self._parse_args(shell, arg_str)
        if (not parsed):
            shell.stdout.write(f"{args}\n")
            shell.stdout.write(f"Usage: {self.usage}\n")
            return None
        return self.callback(shell, args)


    def print_help(self, shell: "Shell") -> None:
        formatter: SmartHelpFormatter = SmartHelpFormatter("")
        formatted_long_desc: str = formatter._fill_text(self.long_desc,
                                                        formatter._width,
                                                        " " * formatter._current_indent)
        shell.stdout.write(f"\033[1m{', '.join([self.name] + self.aliases)}\033[0m\n")
        shell.stdout.write(f"{self.short_desc}\n")
        shell.stdout.write(f"Usage: {self.usage}\n")
        if (len(formatted_long_desc) > 0):
            shell.stdout.write(f"{formatted_long_desc}\n")

        if (len(self.subcommands) > 0):
            shell.stdout.write("\nSubcommands:\n")
            for sub in self.subcommands:
                names: str = ", ".join([sub.name] + sub.aliases)
                shell.stdout.write(f"  \033[1m{names}\033[0m -- {sub.short_desc}\n")


    def _parse_args(self, shell: "Shell", arg_str: str) -> (bool, list | str):
        types: list = self.arg_types
        num_args: str = f"{len(types)}" if not self.last_optional \
                        else f"{len(types) - 1} or {len(types)}"
        if (arg_str is None):
            return (False, f"No arguments provided, expected {num_args}")

        args: list = arg_str.split()
        values: list = []
        if (len(args) > len(types)):
            return (False,
                    f"Incorrect number of arguments, expected {num_args}, found {len(args)}")

        for i, arg in enumerate(args):
            try:
                values.append(types[i](shell, arg))
            except ValueError as e:
                return (False, f"Incorrect type for argument '{arg}' ({e})")
        if (len(args) < len(types) and self.last_optional):
            values.append(self.last_default)

        if (len(values) != len(types)):
            return (False,
                    f"Incorrect number of arguments, expected {num_args}, found {len(args)}")
        return (True, values)


class CommandTypes:

    @staticmethod
    def integer(_: "Shell", string: str) -> int:
        return int(string, 0)


    @staticmethod
    def count(shell: "Shell", string: str) -> int:
        value: int = CommandTypes.integer(shell, string)
        if (value < 0):
            raise ValueError(f"'{string}' is not a count")
        return value


    @staticmethod
    def string(_: "Shell", string: str) -> str:
        return string


    @staticmethod
    def symbol(shell: "Shell", string: str) -> int:
        try:
            return CommandTypes.integer(shell, string)
        except ValueError:
            pass

        if (string not in shell.symbols):
            raise ValueError(f"Symbol '{string}' is not defined")
        return shell.symbols[string]


    @staticmethod
    def symbol_set(shell: "Shell", string: str)-> list:
        return [CommandTypes.symbol(shell, r) for r in string.split(";")]


    @staticmethod
    def address_range(shell: "Shell", string: str) -> (int, int):
        parts: list = string.split(",")
        if (len(parts) not in {1, 2}):
            raise ValueError(
                f"Address range '{string}' is not <start>[,<stop>] or <start>[,<+count>]"
            )

        start: int = CommandTypes.symbol(shell, parts[0])
        if (len(parts) == 1):
            stop: int = start + 16
        else:
            if (parts[1].startswith("+")):
                count: int = CommandTypes.integer(shell, parts[1][1:])
                stop: int = start + count
            else:
                stop: int = CommandTypes.symbol(shell, parts[1])

        return (start, stop)


    @staticmethod
    def watch_range(shell: "Shell", string: str) -> (int, int):
        parts: list = string.split(",")
        if (len(parts) not in {1, 2} or any(len(p) == 0 for p in parts)):
            raise ValueError(
                f"Watch range '{string}' is not <start>[,<stop>] or <start>[,<+count>]"
            )

        start: int = CommandTypes.symbol(shell, parts[0])
        if (len(parts) == 1):
            stop: int = start
        elif (parts[1].startswith("+")):
            count: int = CommandTypes.count(shell, parts[1][1:])
            if (count == 0):
                raise ValueError(f"Watch range '{string}' covers no addresses")
            stop: int = start + count - 1
        else:
            stop: int = CommandTypes.symbol(shell, parts[1])

        if (stop < start):
            raise ValueError(f"Watch range '{string}' ends before it starts")

        address_space: int = len(shell.state.memory)
        if (not 0 <= start <= stop < address_space):
            raise ValueError(f"Watch range '{string}' is outside the address space "
                             f"({0:#x} to {address_space - 1:#x})")
        return (start, stop)


    @staticmethod
    def watch_set(shell: "Shell", string: str) -> list:
        return [CommandTypes.watch_range(shell, r) for r in string.split(";")]


    @staticmethod
    def function(shell: "Shell", string: str) -> Callable:
        return PyFunction.resolve(shell.modules, string)
