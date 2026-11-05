#!/usr/bin/env -S uv run
# /// script
# dependencies = [
#   "pydantic",
#   "plumbum",
# ]
# ///

import json
import sys

import plumbum
from org_agenda.agenda_config import *
from org_agenda.agenda_rofi import *
from org_agenda.agenda_template import write_typst_agenda
from org_agenda.agenda_types import *
from pydantic import TypeAdapter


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
