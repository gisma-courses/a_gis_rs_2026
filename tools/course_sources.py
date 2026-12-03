"""Read course documents with their Quarto content includes expanded."""
from pathlib import Path
import re


def read_source(path):
    path = Path(path)
    return re.sub(
        r"(?m)^\{\{< include ([^\s>]+) >\}\}[ \t]*$",
        lambda match: read_source(path.parent / match[1]).rstrip(),
        path.read_text(),
    )
