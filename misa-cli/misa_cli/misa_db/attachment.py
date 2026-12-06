#!/usr/bin/python3


"""
Python callbacks the shell fires after a simulation step.

A callback is free to modify the State it is handed. Spec.resume detects that by comparing
snapshots and relaunches the trace from the new state, so Attachments.fire reports whether
anything actually changed.

Author: Jonathan Uhler
"""


from dataclasses import dataclass
from enum import StrEnum
from typing import Callable, Iterator
from misa_cli.misa_db.pyfunc import PyFunction
from misa_cli.misa_db.state import State


class AttachmentTrigger(StrEnum):
    STEP = "step"
    WRITE = "write"


class AttachmentError(Exception):
    pass


@dataclass
class Attachment:
    trigger: AttachmentTrigger
    function: Callable
    ranges: list | None = None


    def format_ranges(self) -> str:
        if (self.ranges is None):
            return "any address"
        return "; ".join(f"{start:#06x}" if (start == stop) else f"{start:#06x} - {stop:#06x}"
                         for start, stop in self.ranges)


    def _fires(self, writes: list) -> bool:
        if (self.trigger == AttachmentTrigger.STEP):
            return True
        if (self.ranges is None):
            return len(writes) > 0
        return any(start <= address <= stop
                   for address in writes
                   for start, stop in self.ranges)


class Attachments:

    def __init__(self) -> None:
        self.store: list = []


    def __len__(self) -> int:
        return len(self.store)


    def __iter__(self) -> Iterator:
        return iter(self.store)


    def set(self, attachment: Attachment) -> None:
        self.store = [
            a for a in self.store
            if (a.trigger != attachment.trigger or a.function is not attachment.function)
        ]
        self.store.append(attachment)


    def remove(self, function: Callable) -> int:
        kept: list = [a for a in self.store if a.function is not function]
        removed: int = len(self.store) - len(kept)
        self.store = kept
        return removed


    def clear(self) -> None:
        self.store.clear()


    def fire(self, state: State, writes: list) -> bool:
        firing: list = [a for a in self.store if a._fires(writes)]
        if (len(firing) == 0):
            return False

        before: tuple = state.snapshot()
        for attachment in firing:
            try:
                attachment.function(state)
            except Exception as e:
                raise AttachmentError(f"Attachment '{PyFunction.name(attachment.function)}' "
                                      f"failed ({type(e).__name__}: {e})") from e
        return state.snapshot() != before
