#!/usr/bin/python3


"""
Shared helpers for running the programs of the MISA toolchain as subprocesses.

Every CLI wrapper in this package drives one or more other programs: the Haskell backend of the
same name (whose executable ends in '-exe'), and sometimes the wrapper of another tool. Those
calls all follow the same pattern of running the program with its output captured and reporting
whether it succeeded, so they all go through run_tool.

Author: Jonathan Uhler
"""


from enum import StrEnum
import subprocess
from subprocess import CompletedProcess


class Tool(StrEnum):
    """
    The programs of the MISA toolchain, named as they are invoked on the command line.
    """

    AR      = "misa-ar"
    AS      = "misa-as"
    LD      = "misa-ld"
    NM      = "misa-nm"
    OBJDUMP = "misa-objdump"
    PR      = "misa-pr"
    SPEC    = "misa-spec"


    @property
    def exe(self) -> str:
        """
        Returns the name of the Haskell backend behind this tool, which the CLI wrapper of the
        same name invokes and which must be in the user's PATH.
        """

        return f"{self}-exe"


def format_subprocess_output(process: CompletedProcess) -> str:
    output: str = ""

    has_stdout: bool = len(process.stdout) > 0 if process.stdout is not None else False
    has_stderr: bool = len(process.stderr) > 0 if process.stderr is not None else False

    if (has_stdout):
        output += process.stdout.decode("utf-8")
        if (has_stderr):
            output += "\n"
    if (has_stderr):
        output += process.stderr.decode("utf-8")

    return output


def tool_error(program: str, output: str) -> str:
    """
    Labels the output of a failed program with the name of that program, for callers that report
    the failure themselves instead of passing it to helpers.error.

    Arguments:
      program (str): Name of the program that failed, as it was invoked.
      output (str):  The output of the failed program, which may be empty.

    Returns:
      str: The output of the program prefixed with its name, or a generic message if the program
           failed without printing anything.
    """

    message: str = output.strip()
    return f"{program}: {message if (len(message) > 0) else 'the request was rejected'}"


def run_tool(command: list) -> (bool, str):
    """
    Runs a program of the toolchain to completion with its output captured.

    Arguments:
      command (list): The program to run followed by its arguments, as taken by subprocess.run.

    Returns:
      bool: True if the program exited successfully, False if it failed or could not be run at all.
      str:  On success, the stdout and stderr contents of the program. On failure, that output
            labelled with the name of the program, which can be presented to the user as-is. A
            caller that drives several programs reports which one of them failed this way.
    """

    try:
        result: CompletedProcess = subprocess.run(command, capture_output = True)
    except OSError as e:
        return (False, f"{command[0]}: {e.strerror}")

    output: str = format_subprocess_output(result)
    if (result.returncode != 0):
        return (False, tool_error(command[0], output))
    return (True, output)
