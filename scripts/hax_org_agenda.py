#!/usr/bin/env -S uv run
# /// script
# dependencies = [
#   "pydantic",
#   "plumbum",
#   "beartype",
#   "loguru",
# ]
# ///

import itertools
import json
import sys

import plumbum
from org_agenda.agenda_config import *
from org_agenda.agenda_rofi import *
from org_agenda.agenda_template import write_typst_agenda
from org_agenda.agenda_types import *
from pydantic import TypeAdapter
from org_agenda.agenda_diary import expand_agenda_entry
from loguru import logger


def main() -> None:
    if len(sys.argv) != 2:
        raise SystemExit(1)

    input_path = sys.argv[1]

    with open(input_path, "r", encoding="utf-8") as infile:
        raw_data = json.load(infile)

    groups: list[AgendaGroup] = TypeAdapter(list[AgendaGroup]).validate_python(raw_data)

    now = datetime.now().astimezone()
    begin = (now - timedelta(days=now.weekday())).replace(
        hour=0,
        minute=0,
        second=0,
        microsecond=0,
    )
    end = begin + timedelta(days=7)

    def get_entries(it: AgendaEntry) -> list[AgendaEntry]:
        result = [occ for occ in expand_agenda_entry(it, begin, end)]
        assert 1 <= len(result)
        if "Dishwashing" in it.title:
            for i in result:
                logger.info(f"{i}")
        return result

    groups = [
        group.model_copy(
            update={
                "entries": list(
                    itertools.chain(*[get_entries(it) for it in group.entries])
                )
            }
        )
        for group in groups
    ]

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
