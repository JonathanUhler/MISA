#!/usr/bin/python3


"""
The command tree of misa-db, and the help text the shell prints for each command.

Author: Jonathan Uhler
"""


from typing import Final
from misa_cli.misa_db.callbacks import CommandCallbacks
from misa_cli.misa_db.command import Command, CommandTypes


COMMANDS: Final = [
    Command(
        name       = "attach",
        callback   = None,
        usage      = "attach <breakpoint|step|write>",
        short_desc = "Attach a callback function to execute after a particular trigger condition.",
        long_desc  = ("Callback functions are Python functions provided as /path/to/file.py::func. "
                      "Relative paths are permitted (file.py::func), and are relative to the "
                      "current working directory. Callbacks will be invoked after a simulation "
                      "step which caused the specific trigger, and are expected to have the "
                      "signature `(misa-db.State,) -> None'. The processor State object is passed "
                      "by reference, and may be modified by the callback function."),
        subcommands = [
            Command(
                name       = "breakpoint",
                aliases    = ["break", "b"],
                callback   = CommandCallbacks.callback_attach_breakpoint,
                usage      = "attach breakpoint <func> [sym;...]",
                short_desc = "Attach a callback function to execute after the PC reaches a value.",
                long_desc  = ("By default, the callback will run after the PC reaches any "
                              "breakpoint address set with `breakpoint'. The attachment trigger "
                              "is dynamic, and depends on the list of set breakpoints; deleting "
                              "breakpoints will cause the attachment to no longer trigger for "
                              "those addresses."
                              "\n\n"
                              "A list of one or more symbol names/addresses (separated by "
                              "semicolons) can be provided instead. The attached function will be "
                              "called every time the PC is set to one of those addresses (i.e. "
                              "before the instruction at that address is executed). Despite the "
                              "name of this command, breakpoints do NOT affect when functions "
                              "added with `attach breakpoint <func> <sym;...>' are called. They "
                              "will always be called when the PC reaches one of `sym;...', even "
                              "if no breakpoint is defined there"),
                arg_types  = [CommandTypes.function, CommandTypes.symbol_set],
                last_optional = True
            ),
            Command(
                name       = "step",
                aliases    = ["s"],
                callback   = CommandCallbacks.callback_attach_step,
                usage      = "attach step <func>",
                short_desc = "Attach a callback function execute after every simulator step",
                arg_types  = [CommandTypes.function]
            ),
            Command(
                name       = "write",
                aliases    = ["w"],
                callback   = CommandCallbacks.callback_attach_write,
                usage      = "attach write <func> [start,[stop|+count];...]",
                short_desc = "Attach a callback function execute after writes.",
                long_desc  = ("By default, the callback will run after every write performed with "
                              "the `ST' instruction. Optionally, the trigger can be limited to "
                              "writes to specific addresses. <start> specifies a byte address "
                              "to begin checking, and <stop> specifies an end address (inclusive) "
                              "or <+count> specifies a number of bytes from <start> to check. "
                              "A <start> given on its own checks exactly that one address. "
                              "Multiple ranges can be specified this way, separated by semicolons."
                              "\n\n"
                              "If a symbol file has been loaded and still exists on disk, symbol "
                              "names can also be used as the <start> and <stop> parameters. Symbol "
                              "to address translation will be performed using the most "
                              "recently-loaded symbol definitions."),
                arg_types  = [CommandTypes.function, CommandTypes.watch_set],
                last_optional = True
            )
        ]
    ),
    Command(
        name       = "breakpoint",
        aliases    = ["break", "br", "b"],
        callback   = CommandCallbacks.callback_breakpoint,
        usage      = "breakpoint <addr|sym>",
        short_desc = "Set a breakpoint at an address or imported symbol.",
        long_desc  = ("Breakpoints may be set either by specifying an absolute address in memory "
                      "or by specifying the name of a symbol imported via `symbol-file'. Symbol "
                      "breakpoints will be translated to addresses immediately and thus be "
                      "unaffected by subsequent `symbol-file' commands."
                      "\n\n"
                      "When the program counter is incremented to an address with a breakpoint, "
                      "the `step' and `continue' commands will stop advancing the simulation and "
                      "report the hit breakpoint. Breakpoints must be placed at the lower byte "
                      "of instructions to hit correctly."),
        arg_types  = [CommandTypes.symbol]
    ),
    Command(
        name       = "continue",
        aliases    = ["cont", "c"],
        callback   = CommandCallbacks.callback_continue,
        usage      = "continue",
        short_desc = "Run until a breakpoint or halt."
    ),
    Command(
        name          = "delete",
        aliases       = ["del", "d"],
        callback      = None,
        usage         = "delete <breakpoint|attachment>",
        short_desc    = "Remove a breakpoint or attached function.",
        long_desc     = ("Breakpoints may be deleted either by specifying an absolute address in "
                         "memory of an existing breakpoint or by specifying the name of a symbol "
                         "imported via `symbol-file'. Specifying a symbol will cause a lookup "
                         "of that symbol's address (if imported) and then an attempt to delete "
                         "a breakpoint with that address."
                         "\n\n"
                         "Attached functions must be deleted by providing the path, module, and "
                         "function name used in the `attach' command."
                         "\n\n"
                         "All breakpoints and attached functions can be deleted by omitting the "
                         "optional argument. If a specified breakpoint or attached function does "
                         "not exist, nothing will be deleted."),
        subcommands   = [
            Command(
                name          = "breakpoint",
                aliases       = ["break", "b"],
                callback      = CommandCallbacks.callback_delete_breakpoint,
                usage         = "delete breakpoint [addr|sym]",
                short_desc    = "Remove a specific breakpoint or all breakpoints.",
                arg_types     = [CommandTypes.symbol],
                last_optional = True
            ),
            Command(
                name          = "attachment",
                aliases       = ["attach", "a"],
                callback      = CommandCallbacks.callback_delete_attachment,
                usage         = "delete attachment [func]",
                short_desc    = "Remove attachments with a specific function or all functions.",
                arg_types     = [CommandTypes.function],
                last_optional = True
            )
        ]
    ),
    Command(
        name          = "disassemble",
        aliases       = ["disass"],
        callback      = CommandCallbacks.callback_disassemble,
        usage         = "disassemble [start,[stop|+count]]",
        short_desc    = "Disassemble a specific section of memory",
        long_desc     = ("Default is within +16/-8 bytes of the program counter value. The single "
                         "optional argument specifies a <start> byte address to begin disassembly "
                         "along with an optional <stop> address or offset <+count> from <start>. "
                         "If no stop/count is specified, a count of +16 will be used."
                         "\n\n"
                         "Disassembly runs over the memory the simulator holds at the moment the "
                         "command is given rather than over the file that memory was loaded from, "
                         "so it reflects every write the program has made to instruction memory."
                         "\n\n"
                         "If a symbol file has previously been loaded with `symbol-file', and that "
                         "file still exists on disk, it will be used in the disassembly process to "
                         "fill in immediates and insert labels. Only the more recently-loaded "
                         "file will be used for this purpose."
                         "\n\n"
                         "Additionally, if a symbol file has been loaded, symbol names can be "
                         "used for the <start> and <stop> parameters. Symbol to address "
                         "translation will be performed using the most recently-loaded symbol "
                         "definitions."),
        arg_types     = [CommandTypes.address_range],
        last_optional = True
    ),
    Command(
        name          = "examine",
        aliases       = ["exam", "x"],
        callback      = CommandCallbacks.callback_examine,
        usage         = "examine <start,[stop|+count]>",
        short_desc    = "Dump memory as hex bytes.",
        arg_types     = [CommandTypes.address_range]
    ),
    Command(
        name       = "get",
        callback   = CommandCallbacks.callback_get,
        usage      = "get <name>",
        short_desc = "Get the value of part of the processor's state.",
        long_desc  = ("State <name> parameters are those used by the misa-spec state file grammar. "
                      "Nested fields may be accessed with dot notation (e.g. `registers.rx'), and "
                      "array-like fields may be accessed with Python-style array/slice notation "
                      "(e.g. `memory[0x0000 : 0x0002]')."),
        arg_types  = [CommandTypes.string]
    ),
    Command(
        name       = "info",
        aliases    = ["i"],
        callback   = None,
        usage      = "info <attachments|breakpoints|registers>",
        short_desc = "Display simulator state.",
        subcommands = [
            Command(
                name       = "attachments",
                aliases    = ["attach", "a"],
                callback   = CommandCallbacks.callback_info_attachments,
                usage      = "info attachments",
                short_desc = "Display the list of all attached functions."
            ),
            Command(
                name       = "breakpoints",
                aliases    = ["break", "b"],
                callback   = CommandCallbacks.callback_info_breakpoints,
                usage      = "info breakpoints",
                short_desc = "Display the list of all active breakpoints."
            ),
            Command(
                name       = "registers",
                aliases    = ["reg", "r"],
                callback   = CommandCallbacks.callback_info_registers,
                usage      = "info registers",
                short_desc = "Display the contents of all general purpose and special registers."
            )
        ]
    ),
    Command(
        name       = "interrupt",
        aliases    = ["int"],
        callback   = CommandCallbacks.callback_interrupt,
        usage      = "interrupt",
        short_desc = "Assert the processor's interrupt pin.",
        long_desc  = ("An edge is applied to the interrupt pin now, which sets CNTXT.PendIr unless "
                      "the processor is halted or the Interrupt Extension is disabled. The pending "
                      "interrupt is taken on the next step if interrupts are not masked "
                      "(CNTXT.EnIr set and CNTXT.InIr clear), and otherwise stays pending until "
                      "they are unmasked. To force CNTXT bits directly instead, bypassing the "
                      "rules for when a pin edge is recorded, use `set special.cntxt <value>'.")
    ),
    Command(
        name          = "load",
        callback      = CommandCallbacks.callback_load,
        usage         = "load <file> [offset]",
        short_desc    = "Load a binary image into memory and reset the simulator.",
        long_desc     = ("Given any file path, `load' will read the contents of the file and begin "
                         "loading bytes from the start of the file into the simulator memory at "
                         "the address given by [offset]. Loading ends when either the entire file "
                         "has been loaded, or the end of memory is reached. Bytes in the simulator "
                         "memory that are not touched by `load' have an undefined initial state."
                         "\n\n"
                         "After loading is completed, the simulator is reset in an equivalent "
                         "manner to executing the `reset' command. If the file fails to open, "
                         "the simulator state will not be affected."),
        arg_types     = [CommandTypes.string, CommandTypes.integer],
        last_optional = True,
        last_default  = 0x0000
    ),
    Command(
        name       = "quit",
        aliases    = ["q"],
        callback   = CommandCallbacks.callback_quit,
        usage      = "quit",
        short_desc = "Exit the simulator"
    ),
    Command(
        name       = "reset",
        callback   = CommandCallbacks.callback_reset,
        usage      = "reset",
        short_desc = "Jump to the reset vector.",
        long_desc  = ("Resetting the processor performs all steps required by the MISA instruction "
                      "set architecture. Upon reset, the program counter will be set to the "
                      "address of the reset vector. The processor will immediately be ready for "
                      "instruction execution via `step' or `continue'.")
    ),
    Command(
        name       = "run",
        callback   = None,
        usage      = "run <commands|function>",
        short_desc = "Run a Python script or command sequence.",
        long_desc  = ("Script functions are Python functions provided as /path/to/file.py::func. "
                      "See `help attach' for more information on such functions."
                      "\n\n"
                      "Command files are text files with contain a sequence of newline-separated "
                      "commands to execute in order. `run commands <file>' is equivalent to typing "
                      "out each command in <file> into this command prompt."),
        subcommands = [
            Command(
                name       = "commands",
                aliases    = ["cmd", "c"],
                callback   = CommandCallbacks.callback_run_commands,
                usage      = "run commands <file>",
                short_desc = "Run a sequence of CLI commands from a file.",
                arg_types  = [CommandTypes.string]
            ),
            Command(
                name       = "function",
                aliases    = ["func", "f"],
                callback   = CommandCallbacks.callback_run_function,
                usage      = "run function <func>",
                short_desc = "Run a Python function.",
                arg_types  = [CommandTypes.function]
            )
        ]
    ),
    Command(
        name       = "set",
        callback   = CommandCallbacks.callback_set,
        usage      = "set <name> <value>",
        short_desc = "Set part of the processor's state to a specific value.",
        long_desc  = ("State <name> parameters are those used by the misa-spec state file grammar. "
                      "Nested fields may be accessed with dot notation (e.g. `registers.rx'), and "
                      "array-like fields may be accessed with Python-style array/slice notation "
                      "(e.g. `memory[0x0000 : 0x0002] = [0xA5, 0xA5]')."
                      "\n\n"
                      "Values are checked for the correct type and basic ranges (e.g. 0x00-0xFF "
                      "for registers). Functional dependencies are not checked, and the user must "
                      "be careful not to create a semantically invalid state."),
        arg_types = [CommandTypes.string, CommandTypes.string]
    ),
    Command(
        name          = "step",
        aliases       = ["si", "s"],
        callback      = CommandCallbacks.callback_step,
        usage         = "step [n]",
        short_desc    = "Single-step by a certain number of instructions.",
        long_desc     = ("If the processor is not halted, at most [n] instructions will be "
                         "simulated. Stepping of many instructions will end early if the "
                         "processor halts for any reason. Faults and system calls will not stop "
                         "the instruction stepping. By default, [n] is 1."),
        arg_types     = [CommandTypes.count],
        last_optional = True,
        last_default  = 1
    ),
    Command(
        name       = "symbol-file",
        aliases    = ["symbol", "sym"],
        callback   = CommandCallbacks.callback_symbol_file,
        usage      = "symbol-file <file>",
        short_desc = "Load the symbol table from an object file.",
        long_desc  = ("Given a path to a MISA_LF object file, `symbol-file` will read the symbol "
                      "table from that object file and save the mapping of symbol names and "
                      "addresses for use by `breakpoint' and other commands."
                      "\n\n"
                      "If multiple loaded files contain the same symbol definition, only the "
                      "address of the last file loaded will be preserved. However, breakpoints "
                      "or other persistent references to the old symbol address will not be "
                      "retroactively changed by a new load."
                      "\n\n"
                      "Since object files use symbol addresses relative to the code segment in "
                      "a single translation unit, the recommended usage of `symbol-file' is with "
                      "the debug object file generated by `misa-ld -g <file>'. The flat binary "
                      "generated by the linker can be loaded with `load', the debug symbol file "
                      "can be loaded to easily reference symbols within the loaded binary."),
        arg_types  = [CommandTypes.string]
    )
]
