#!/usr/bin/python3


"""
The checked-field strong typing used for the simulator state that users may modify.

A Checked field holds a checker function from StateTypes and refuses any value that function
rejects, so garbage can never be written into a State. CheckedRecord collects those fields and
rejects assignment to names that are not fields at all. StateArray is the container equivalent,
checking one element at a time.

Author: Jonathan Uhler
"""


from typing import Any, Callable, ClassVar
from misa_cli.helpers import parse_int


class StateTypes:

    PERMISSION_FLAGS: ClassVar[str] = "rwx"

    @staticmethod
    def integer(minimum: int, maximum: int) -> Callable:
        def check_integer(value: Any) -> int:
            int_value: int = parse_int(value)
            if (minimum <= int_value <= maximum):
                return int_value
            raise ValueError(f"'{value}' is not between {minimum:#x} and {maximum:#x}")
        return check_integer


    @staticmethod
    def hardwired(constant: int) -> Callable:
        def check_hardwired(value: Any) -> int:
            if (parse_int(value) == constant):
                return constant
            raise ValueError(f"'{value}' is not writable, it is hardwired to {constant:#x}")
        return check_hardwired


    @staticmethod
    def boolean(value: Any) -> bool:
        if (isinstance(value, bool)):
            return value

        cleaned_value: str = str(value).strip().lower()
        if (cleaned_value == "true"):
            return True
        if (cleaned_value == "false"):
            return False
        raise ValueError(f"'{value}' is not a boolean")


    @staticmethod
    def permissions(value: Any) -> str | None:
        if (value is None):
            return None

        flags: str = StateTypes.PERMISSION_FLAGS
        cleaned_value: str = str(value).strip().lower()
        if (cleaned_value == "-"):
            return "-"
        if (len(cleaned_value) == 0 or any(c not in flags for c in cleaned_value)):
            raise ValueError(f"'{value}' is not a permission string ('r', 'w', 'x', or '-')")
        return "".join(c for c in flags if c in cleaned_value)


    @staticmethod
    def record(record_type: type, hint: str) -> Callable:
        def check_record(value: Any) -> Any:
            if (isinstance(value, record_type)):
                return value
            raise ValueError(f"cannot be assigned directly, {hint}")
        return check_record


    @staticmethod
    def container(name: str) -> Callable:
        def check_container(value: Any) -> "StateArray":
            if (isinstance(value, StateArray) and value.name == name):
                return value
            raise ValueError(f"cannot be assigned directly, use indexed/slice assignment "
                             f"({name}[...] = ...) instead")
        return check_container


class StateArray:

    ADDRESS_SPACE: ClassVar[int] = 0x10000

    def __init__(self, name: str, length: int,
                 elem_type: Callable, fill: Any, packed: bool = False) -> None:
        self.name: str = name
        self.length: int = length
        self.elem_type: Callable = elem_type
        self.packed: bool = packed
        self.store: bytearray | list = \
            bytearray([fill]) * length if packed else [fill] * length


    @staticmethod
    def make_memory() -> "StateArray":
        return StateArray("memory", StateArray.ADDRESS_SPACE, StateTypes.integer(0x00, 0xFF), 0x00,
                          packed = True)


    @staticmethod
    def make_mpu() -> "StateArray":
        return StateArray("mpu", 4, StateTypes.integer(0x0000, 0xFFFF), 0x0000)


    @staticmethod
    def make_caps() -> "StateArray":
        return StateArray("caps", StateArray.ADDRESS_SPACE, StateTypes.permissions, "rwx")


    def _offset(self, key: Any, limit: int) -> int:
        try:
            index: int = parse_int(key)
        except ValueError as e:
            raise ValueError(f"{self.name} cannot be indexed by {key!r} ({e})") from e

        if (not 0 <= index <= limit):
            raise ValueError(f"index {index:#x} is out of range for {self.name} "
                             f"({0:#x} to {limit:#x})")
        return index


    def _element(self, where: str, value: Any) -> Any:
        try:
            return self.elem_type(value)
        except ValueError as e:
            raise ValueError(f"{self.name}[{where}]: {e}") from e


    def _bounds(self, key: slice) -> (int, int):
        if (key.step is not None and key.step != 1):
            raise ValueError(f"{self.name} slices must be contiguous (step of 1)")

        start: int = 0 if key.start is None else self._offset(key.start, self.length - 1)
        stop: int = self.length if key.stop is None else self._offset(key.stop, self.length)
        if (stop < start):
            raise ValueError(f"{self.name} slice {start:#x} to {stop:#x} ends before it starts")
        return (start, stop)


    def __getitem__(self, key: Any) -> Any:
        if (isinstance(key, slice)):
            start, stop = self._bounds(key)
            return list(self.store[start : stop])
        return self.store[self._offset(key, self.length - 1)]


    def __setitem__(self, key: Any, value: Any) -> None:
        if (not isinstance(key, slice)):
            index: int = self._offset(key, self.length - 1)
            self.store[index] = self._element(f"{index:#x}", value)
            return

        start, stop = self._bounds(key)
        count: int = stop - start

        if (value is None or isinstance(value, (str, int, bool))):
            broadcast: Any = self._element(f"{start:#x}:{stop:#x}", value)
            self.store[start : stop] = \
                bytes([broadcast]) * count if self.packed else [broadcast] * count
            return

        if (self.packed and isinstance(value, (bytes, bytearray, memoryview))):
            if (len(value) != count):
                raise ValueError(f"{self.name} slice needs {count} values, found {len(value)}")
            try:
                self.store[start : stop] = value
            except ValueError as e:
                raise ValueError(f"{self.name}[{start:#x}:{stop:#x}]: {e}") from e
            return

        elements: list = \
            [self._element(f"{start + i:#x}", v) for i, v in enumerate(value)]
        if (len(elements) != count):
            raise ValueError(f"{self.name} slice needs {count} values, found {len(elements)}")
        self.store[start : stop] = bytes(elements) if self.packed else elements


    def runs(self) -> list:
        groups: list = []
        for index, value in enumerate(self.store):
            if (len(groups) > 0 and groups[-1][2] == value):
                groups[-1] = (groups[-1][0], index, value)
            else:
                groups.append((index, index, value))
        return groups


    def __len__(self) -> int:
        return self.length


    def __iter__(self) -> Any:
        return iter(self.store)


    def __eq__(self, other: Any) -> bool:
        if (not isinstance(other, StateArray)):
            return NotImplemented
        return (self.name, self.store) == (other.name, other.store)


    def __repr__(self) -> str:
        return f"StateArray(name = {self.name!r}, length = {self.length})"


class Checked:

    UNSET: ClassVar = object()

    def __init__(self, checker: Callable, default: Any = UNSET,
                 factory: Callable | None = None) -> None:
        if (default is self.UNSET and factory is None):
            raise ValueError("a checked field needs either a default or a factory")

        self.checker: Callable = checker
        self.default: Any = default
        self.factory: Callable | None = factory
        self.name: str = "?"
        self.owner: str = "?"
        self.slot: str = "?"


    def __set_name__(self, owner: type, name: str) -> None:
        self.name = name
        self.owner = owner.__name__
        self.slot = f"_{name}"


    def __get__(self, obj: Any, owner: type = None) -> Any:
        if (obj is None):
            return self.UNSET if (self.factory is not None) else self.default
        if (self.slot not in obj.__dict__):
            raise AttributeError(f"{self.owner}.{self.name} has not been initialized")
        return obj.__dict__[self.slot]


    def __set__(self, obj: Any, value: Any) -> None:
        if (value is self.UNSET and self.factory is not None):
            obj.__dict__[self.slot] = self.factory()
            return

        try:
            obj.__dict__[self.slot] = self.checker(value)
        except ValueError as e:
            raise ValueError(f"{self.owner}.{self.name}: {e}") from e


class CheckedRecord:

    CHECKED_FIELDS: ClassVar[frozenset] = frozenset()


    def __init_subclass__(cls, **kwargs: Any) -> None:
        super().__init_subclass__(**kwargs)
        names: set = set()
        for klass in cls.__mro__:
            names.update(name for name, value in vars(klass).items() if isinstance(value, Checked))
        cls.CHECKED_FIELDS = frozenset(names)


    def __setattr__(self, name: str, value: Any) -> None:
        if (name not in self.CHECKED_FIELDS):
            raise ValueError(f"unknown state member '{name}' being assigned value '{value}'")
        super().__setattr__(name, value)
