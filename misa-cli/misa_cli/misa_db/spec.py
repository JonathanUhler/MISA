#!/usr/bin/python3


"""
Interactions with the misa-spec simulator.

Author: Jonathan Uhler
"""


import os
import subprocess
from subprocess import Popen
from typing import ClassVar, Iterator
from misa_cli.tools import Tool, run_tool, tool_error
from misa_cli.misa_db.attachment import AttachmentError
from misa_cli.misa_db.state import State


class Spec:

    RECORD_SEPARATOR: ClassVar[str] = "---"

    @staticmethod
    def _scratch_file(shell: "Shell", name: str, data: bytes) -> str:
        path: str = os.path.join(shell.workdir.name, name)
        with open(path, "wb") as f:
            f.write(data)
        return path


    @staticmethod
    def memory_path(shell: "Shell") -> str:
        return Spec._scratch_file(shell, "memory.bin", bytes(shell.state.memory.store))


    @staticmethod
    def _state_path(shell: "Shell") -> str:
        return Spec._scratch_file(shell, "state.txt", shell.state.serialize().encode("utf-8"))


    @staticmethod
    def _memmap_path(shell: "Shell") -> str:
        regions: list = [f"memory {low:#06x} - {high:#06x} : {permissions} ;"
                         for low, high, permissions in shell.state.caps.runs()
                         if permissions is not None]
        return Spec._scratch_file(shell, "memmap.ld", ("\n".join(regions) + "\n").encode("utf-8"))


    @staticmethod
    def _initial(shell: "Shell", memmap: str | None) -> (bool, str):
        return run_tool([
            Tool.SPEC.exe, "q0", Spec.memory_path(shell), "0",
            f"{shell.state.special.extns:#06x}", "-",
            Spec._memmap_path(shell) if (memmap is None) else memmap
        ])


    @staticmethod
    def restart(shell: "Shell", memmap: str | None) -> (bool, str):
        ran, output = Spec._initial(shell, memmap)
        if (not ran):
            return (False, output)

        reset: State = State()
        try:
            reset.deserialize(output)
        except ValueError as e:
            return (False, f"{Tool.SPEC.exe} reported a state misa-db cannot read ({e})")

        shell.state = reset
        return (True, "")


    @staticmethod
    def assert_pin(shell: "Shell") -> (bool, str):
        ran, output = run_tool([Tool.SPEC.exe, "qi", Spec._state_path(shell), "0", "0"])
        if (not ran):
            return (False, output)

        asserted: State = State()
        try:
            asserted.deserialize(output)
        except ValueError as e:
            return (False, f"{Tool.SPEC.exe} reported a state misa-db cannot read ({e})")

        shell.state = asserted
        return (True, "")


    @staticmethod
    def load(shell: "Shell", path: str, offset: int, memmap: str | None) -> (bool, str):
        try:
            with open(path, "rb") as f:
                image: bytes = f.read()
        except OSError as e:
            return (False, f"{path}: {e.strerror}")

        address_space: int = len(shell.state.memory)
        if (not 0 <= offset < address_space):
            return (False, f"offset {offset:#x} is outside the address space "
                           f"({0:#x} to {address_space - 1:#x})")

        loaded: bytes = image[: address_space - offset]
        shell.state.memory[offset : offset + len(loaded)] = loaded
        return Spec.restart(shell, memmap)


    @staticmethod
    def _trace(shell: "Shell", limit: int | None) -> Popen:
        return subprocess.Popen(
            [Tool.SPEC.exe, "qi", Spec._state_path(shell),
             "-" if (limit is None) else f"{limit}", "-", "trace"],
            stdout = subprocess.PIPE,
            stderr = subprocess.PIPE,
            text = True,
            bufsize = 1
        )


    @staticmethod
    def _records(process: Popen) -> Iterator:
        record: list = []
        reported: bool = False

        for line in process.stdout:
            reported = True
            if (line.strip() == Spec.RECORD_SEPARATOR):
                yield "".join(record)
                record = []
            else:
                record.append(line)
        if (reported):
            yield "".join(record)


    @staticmethod
    def _close(process: Popen) -> str:
        if (process.poll() is None):
            process.kill()

        errors: str = process.stderr.read()
        process.stdout.close()
        process.stderr.close()
        process.wait()
        return errors


    @staticmethod
    def resume(shell: "Shell", limit: int | None) -> None:
        if (shell.state.halted):
            shell.stdout.write("Simulator is halted.\n")
            return

        remaining: int | None = limit
        steps: int = 0
        hit: int | None = None
        stopped: str = ""

        while True:
            try:
                process: Popen = Spec._trace(shell, remaining)
            except OSError as e:
                shell.stdout.write(f"{Tool.SPEC.exe}: {e.strerror}\n")
                return

            records: Iterator = Spec._records(process)
            first: str | None = None
            mutated: bool = False

            try:
                first = next(records, None)
                if (first is not None):
                    shell.state.deserialize(first)
                    for record in records:
                        writes: list = shell.state.deserialize(record)
                        steps += 1
                        if (remaining is not None):
                            remaining -= 1

                        mutated = shell.attachments.fire(shell, writes)
                        if (shell.state.pc in shell.breakpoints):
                            hit = shell.state.pc
                            break
                        if (mutated):
                            break
            except KeyboardInterrupt:
                stopped = f"Interrupted after {steps} steps."
            except AttachmentError as e:
                stopped = f"{e} after {steps} steps."
            except ValueError as e:
                stopped = f"{Tool.SPEC.exe} reported a record misa-db cannot read ({e})."

            errors: str = Spec._close(process)
            if (first is None):
                shell.stdout.write(f"{tool_error(Tool.SPEC.exe, errors)}\n")
                return

            if (not (mutated and hit is None and len(stopped) == 0
                     and not shell.state.halted and remaining != 0)):
                break

        if (len(stopped) > 0):
            shell.stdout.write(f"{stopped}\n")
        elif (hit is not None):
            shell.stdout.write(f"Breakpoint hit at {hit:#06x} after {steps} steps.\n")
        elif (shell.state.halted):
            shell.stdout.write(f"Simulator halted after {steps} steps "
                               f"(cause {shell.state.special.cause:#06x}).\n")
        shell.stdout.write(f"PC = {shell.state.pc:#06x}\n")
