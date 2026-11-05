#!/usr/bin/env -S uv run
# /// script
# dependencies = [
#   "pydantic",
#   "plumbum",
# ]
# ///

import enum
import json
import math
import re
import subprocess
import sys
from dataclasses import dataclass
from datetime import datetime, timedelta
from html import escape
from pathlib import Path
import plumbum

from pydantic import BaseModel, ConfigDict, Field, TypeAdapter, field_validator

from org_agenda.agenda_config import *
from org_agenda.agenda_template import write_typst_agenda
from org_agenda.agenda_types import *
from org_agenda.agenda_rofi import *

def main() -> None:
    if len(sys.argv) != 2:
        raise SystemExit(1)

    input_path = sys.argv[1]

    with open(input_path, "r", encoding="utf-8") as infile:
        raw_data = json.load(infile)

    groups = TypeAdapter(list[AgendaGroup]).validate_python(raw_data)
    write_typst_agenda(groups)
    plumbum.local["typst"].run(["compile", "/tmp/agenda.typ"])

    has_entries = any(group.entries for group in groups)
    if not has_entries:
        raise SystemExit(0)

    items = build_display_items(groups)
    selected = run_rofi(items)

    if selected is None:
        return

    print(json.dumps(selected.model_dump(by_alias=True, mode="json")))


if __name__ == "__main__":
    main()
