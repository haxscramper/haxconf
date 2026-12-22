#!/usr/bin/env python

import subprocess
import sys
from pathlib import Path

relativeFile, file, workspaceFolder, lineNumber, fileExtname, selectedText = sys.argv[
    1:]

source_file = Path(file)
selectedText = selectedText.strip("\n")

if selectedText:
    content = source_file.read_text()
    offset = content.find(selectedText)

    if offset != -1:
        start_line = content.count("\n", 0, offset) + 1
        end_line = start_line + selectedText.count("\n")
        lineNumber = f"{start_line}-{end_line}"

language = fileExtname.removeprefix(".")

if language == "hpp":
    language = "cpp"
elif file.endswith("CMakeLists.txt"):
    language = "cmake"

if source_file.is_relative_to(workspaceFolder):
    file = relativeFile

whole_file_marker = ""

if selectedText:
    content = source_file.read_text()
    offset = content.find(selectedText)

    if offset != -1:
        start_line = content.count("\n", 0, offset) + 1
        end_line = start_line + selectedText.count("\n")
        lineNumber = f"{start_line}-{end_line}"

        if selectedText == content.strip("\n"):
            whole_file_marker = " (whole file)"

markdown = f"""
`{file}:{lineNumber}`:{whole_file_marker}

```{language}
{selectedText}
```
"""

print(markdown)

subprocess.run(["copyq", "add", "-"], input=markdown, text=True, check=True)
subprocess.run(["copyq", "copy", "-"], input=markdown, text=True, check=True)
subprocess.run(["notify-send", "Selection OK"], text=True, check=True)

