#!/usr/bin/python3


"""
Functional implementations of misa-db shell commands.

Every callback takes the shell and the list of values its command's arg_types produced, and
reports to the user by writing to shell.stdout rather than printing, so a command file or a test
can capture the output.

Author: Jonathan Uhler
"""


from dataclasses import fields
import os
import re
from typing import Final
from misa_cli.tools import Tool, run_tool
from misa_cli.misa_db.attachment import Attachment, AttachmentTrigger
from misa_cli.misa_db.pyfunc import PyFunction
from misa_cli.misa_db.spec import Spec
from misa_cli.misa_db.state import CntxtField


class CommandCallbacks:

    @staticmethod
    def callback_load(shell: "Shell", args: list) -> None:
        loaded, output = Spec.load(shell, args[0], args[1], memmap = None)
        if (not loaded):
            shell.stdout.write(f"{output}\n")
            return
        shell.stdout.write(f"PC = {shell.state.pc:#06x}\n")


    @staticmethod
    def callback_symbol_file(shell: "Shell", args: list) -> None:
        named, output = run_tool([Tool.NM, args[0]])
        if (not named):
            shell.stdout.write(f"{output}\n")
            return

        new_symbols: dict = {
            sym: int(addr, 16)
            for addr, sym in re.findall(r"<- ([0-9a-fA-F]{4}) ([a-zA-Z0-9_]+)", output)
        }
        shell.symbols.update(new_symbols)
        shell.last_sym_file = args[0]
        shell.stdout.write(f"Imported {len(new_symbols)} new symbols\n")


    @staticmethod
    def callback_disassemble(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            start, stop = max(0x0000, shell.state.pc - 8), min(0xFFFF, shell.state.pc + 16)
        else:
            start, stop = args[0]

        sym_file_options: list = \
            ["-g", f"{shell.last_sym_file}"] if shell.last_sym_file is not None else []
        disassembled, output = run_tool(
            [
                Tool.OBJDUMP, "-D", Spec.memory_path(shell),
                "--start-address", f"{start}",
                "--stop-address", f"{stop}",
                *sym_file_options
            ])
        if (not disassembled):
            shell.stdout.write(f"{output}\n")
            return

        pc_str: str = "0x{:04X}".format(shell.state.pc)
        lines_with_pc: list = [
            ("->" if line.startswith(pc_str) else "  ") + "  " + line
            for line in output.splitlines()
        ]
        shell.stdout.write("\n".join(lines_with_pc) + "\n")


    @staticmethod
    def callback_reset(shell: "Shell", _: list) -> None:
        reset, output = Spec.restart(shell, memmap = None)
        if (not reset):
            shell.stdout.write(f"{output}\n")
            return
        shell.stdout.write(f"PC = {shell.state.pc:#06x}\n")


    @staticmethod
    def callback_step(shell: "Shell", args: list) -> None:
        Spec.resume(shell, args[0])


    @staticmethod
    def callback_continue(shell: "Shell", _: list) -> None:
        Spec.resume(shell, None)


    @staticmethod
    def callback_interrupt(shell: "Shell", _: list) -> None:
        asserted, output = Spec.assert_pin(shell)
        if (not asserted):
            shell.stdout.write(f"{output}\n")
            return

        if (shell.state.special.cntxt_field(CntxtField.PEND_IR)):
            shell.stdout.write("Interrupt is pending.\n")
        else:
            shell.stdout.write(
                "The pin edge had no effect (the processor is halted or the "
                "Interrupt Extension is disabled).\n"
            )


    @staticmethod
    def callback_breakpoint(shell: "Shell", args: list) -> None:
        shell.breakpoints.add(args[0])
        shell.stdout.write(f"Breakpoint set at {args[0]:#06x}.\n")


    @staticmethod
    def callback_delete_breakpoint(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            shell.breakpoints.clear()
            shell.stdout.write("All breakpoints cleared.\n")
        else:
            removed: True = args[0] in shell.breakpoints
            shell.breakpoints.discard(args[0])
            shell.stdout.write(
                f"Breakpoint at {args[0]:#06x} removed.\n" if removed else
                f"No breakpoint set at {args[0]:#06x}.\n"
            )


    @staticmethod
    def callback_delete_attachment(shell: "Shell", args: list) -> None:
        if (args[0] is None):
            shell.attachments.clear()
            shell.stdout.write("All attachments removed.\n")
            return

        name: str = PyFunction.name(args[0])
        removed: int = shell.attachments.remove(args[0])
        shell.stdout.write(
            f"Removed {removed} attachment{'' if (removed == 1) else 's'} for {name}.\n"
            if (removed > 0) else f"Nothing is attached for {name}.\n"
        )


    @staticmethod
    def callback_info_attachments(shell: "Shell", _: list) -> None:
        if (len(shell.attachments) == 0):
            shell.stdout.write("No attachments set.\n")
            return

        for attachment in shell.attachments:
            shell.stdout.write(f"  {attachment.trigger:<6} "
                               f"{PyFunction.name(attachment.function)}")
            if (attachment.trigger in {AttachmentTrigger.BREAKPOINT, AttachmentTrigger.WRITE}):
                shell.stdout.write(f" ({attachment.format_ranges(shell)})")
            shell.stdout.write("\n")


    @staticmethod
    def callback_info_registers(shell: "Shell", _: list) -> None:
        PER_LINE: Final = 2

        for index, reg in enumerate(fields(shell.state.registers)):
            val: int = getattr(shell.state.registers, reg.name)
            shell.stdout.write(f"  {reg.name.upper():<12} {val:#04x}  ({val:3d})")
            if ((index + 1) % PER_LINE == 0):
                shell.stdout.write("\n")

        shell.stdout.write("\n")

        for csr in fields(shell.state.special):
            val = getattr(shell.state.special, csr.name)
            shell.stdout.write(f"  {csr.name.upper():<8} {val:#06x}  ({val:5d})\n")

        decoded: list = [
            f"{field.label}={shell.state.special.cntxt_field(field):#x}" if (field.width > 1)
            else f"{field.label}={shell.state.special.cntxt_field(field)}"
            for field in CntxtField
        ]
        shell.stdout.write(f"  {'':<8} {' '.join(decoded)}\n")

        shell.stdout.write(f"  {'PC':<8} {shell.state.pc:#06x}  ({shell.state.pc:5d})\n")


    @staticmethod
    def callback_info_breakpoints(shell: "Shell", _: list) -> None:
        if (len(shell.breakpoints) == 0):
            shell.stdout.write("No breakpoints set.\n")
            return

        for addr in sorted(shell.breakpoints):
            shell.stdout.write(f"  {addr:#06x}")
            sym: str = next((k for k, v in shell.symbols.items() if v == addr), None)
            if (sym is not None):
                shell.stdout.write(f" ({sym})")
            shell.stdout.write("\n")


    @staticmethod
    def callback_examine(shell: "Shell", args: list) -> None:
        PER_LINE: Final = 8
        start, stop = args[0]
        address_space: int = len(shell.state.memory)

        if (not 0 <= start < address_space or not 0 <= stop < address_space):
            shell.stdout.write(f"{start:#x} - {stop:#x} is outside the address space "
                               f"({0:#x} to {address_space - 1:#x})\n")
            return

        for i in range(start, stop, PER_LINE):
            chunk: list = shell.state.memory[i : min(i + PER_LINE, stop, address_space)]
            hex_part: str = " ".join(f"{b:02x}" for b in chunk)
            ascii_part: str = "".join(chr(b) if 32 <= b <= 126 else "." for b in chunk)
            shell.stdout.write(f"  {i:#06x}:  {hex_part:<23}  {ascii_part}\n")


    @staticmethod
    def callback_get(shell: "Shell", args: list) -> None:
        try:
            exec(f"shell.stdout.write(f'{{shell.state.{args[0]}}}\\n')")
        except Exception as e:
            shell.stdout.write(
                f"Cannot get `{args[0]}` ({type(e).__name__}: {e})\n"
            )


    @staticmethod
    def callback_set(shell: "Shell", args: list) -> None:
        assignment: str = f"{args[0]} = '{args[1]}'"
        try:
            exec(f"shell.state.{assignment}")
        except Exception as e:
            shell.stdout.write(
                f"Assignment `{assignment}` failed ({type(e).__name__}: {e})\n"
            )


    @staticmethod
    def callback_attach_breakpoint(shell: "Shell", args: list) -> None:
        attachment: Attachment = Attachment(AttachmentTrigger.BREAKPOINT, args[0], args[1])
        shell.attachments.set(attachment)
        shell.stdout.write(f"Attached {PyFunction.name(args[0])} after PC reaches "
                           f"{attachment.format_ranges(shell)}.\n")


    @staticmethod
    def callback_attach_step(shell: "Shell", args: list) -> None:
        shell.attachments.set(Attachment(AttachmentTrigger.STEP, args[0]))
        shell.stdout.write(f"Attached {PyFunction.name(args[0])} after every step.\n")


    @staticmethod
    def callback_attach_write(shell: "Shell", args: list) -> None:
        attachment: Attachment = Attachment(AttachmentTrigger.WRITE, args[0], args[1])
        shell.attachments.set(attachment)
        shell.stdout.write(f"Attached {PyFunction.name(args[0])} after writes to "
                           f"{attachment.format_ranges(shell)}.\n")


    @staticmethod
    def callback_run_function(shell: "Shell", args: list) -> None:
        try:
            args[0](shell.state)
        except Exception as e:
            shell.stdout.write(
                f"Function '{PyFunction.name(args[0])}' failed ({type(e).__name__}: {e})\n"
            )


    @staticmethod
    def callback_run_commands(shell: "Shell", args: list) -> bool | None:
        path: str = os.path.abspath(args[0])
        try:
            with open(path, "r", encoding = "utf-8") as f:
                lines: list = f.read().splitlines()
        except OSError as e:
            shell.stdout.write(f"{args[0]}: {e.strerror}\n")
            return None

        for number, raw in enumerate(lines, start = 1):
            line: str = raw.strip()
            if (len(line) == 0):
                continue
            shell.stdout.write(f"> {line}\n")
            if (shell.onecmd(line)):
                return True
        return None


    @staticmethod
    def callback_quit(shell: "Shell", _: list) -> bool:
        shell.save_history()
        shell.stdout.write("Goodbye.\n")
        return True
