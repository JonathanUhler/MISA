#!/usr/bin/python3


"""
Resolution of the '<file>::<function>' references the shell takes for callbacks and scripts.

Modules are cached by absolute path, which is what lets `delete attachment' match an attached
function by identity: naming the same file twice hands back the same function object.

Author: Jonathan Uhler
"""


import importlib.util
from importlib.machinery import ModuleSpec
import os
from types import ModuleType
from typing import Any, Callable, ClassVar


class PyFunction:

    SEPARATOR: ClassVar[str] = "::"


    @staticmethod
    def name(function: Callable) -> str:
        path: str = getattr(getattr(function, "__code__", None), "co_filename", "")
        name: str = getattr(function, "__name__", repr(function))
        return f"{path}{PyFunction.SEPARATOR}{name}" if (len(path) > 0) else name


    @staticmethod
    def resolve(cache: dict, string: str) -> Callable:
        path, separator, name = string.partition(PyFunction.SEPARATOR)
        if (len(separator) == 0 or len(path) == 0 or len(name) == 0):
            raise ValueError(f"Function '{string}' is not "
                             f"<file>{PyFunction.SEPARATOR}<function>")

        function: Any = getattr(PyFunction._load_module(cache, path), name, None)
        if (function is None):
            raise ValueError(f"Function '{name}' is not defined in '{path}'")
        if (not callable(function)):
            raise ValueError(f"'{name}' in '{path}' is not a function")
        return function


    @staticmethod
    def _load_module(cache: dict, path: str) -> ModuleType:
        full_path: str = os.path.abspath(path)
        if (full_path in cache):
            return cache[full_path]

        name: str = os.path.splitext(os.path.basename(full_path))[0]
        spec: ModuleSpec | None = importlib.util.spec_from_file_location(name, full_path)
        if (spec is None or spec.loader is None):
            raise ValueError(f"'{path}' is not a Python module")

        module: ModuleType = importlib.util.module_from_spec(spec)
        try:
            spec.loader.exec_module(module)
        except OSError as e:
            raise ValueError(f"'{path}' could not be read ({e.strerror})") from e
        except Exception as e:
            raise ValueError(f"'{path}' failed to load ({type(e).__name__}: {e})") from e

        cache[full_path] = module
        return module
