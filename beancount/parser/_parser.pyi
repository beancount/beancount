import io
from typing import Any
from typing import BinaryIO
from typing import Iterator

from beancount.parser import lexer

class Parser:
    def __init__(self, builder: lexer.LexBuilder, debug: bool = ...) -> None: ...
    def parse(
        self,
        file: io.IOBase | BinaryIO,
        filename: str | None = ...,
        lineno: int = ...,
    ) -> None: ...
    def lex(
        self,
        file: io.IOBase | BinaryIO,
        filename: str | None = ...,
        lineno: int = ...,
    ) -> Iterator[tuple[str, int, bytes, Any]]: ...
