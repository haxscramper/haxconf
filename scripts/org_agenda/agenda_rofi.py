#!/usr/bin/env python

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

from org_agenda.agenda_types import *

def make_cell(
    text: str | None,
    width: int,
    align: str,
    color: str | None,
    bold: bool,
) -> str:
    content_text: str = "" if text is None else str(text)

    if align == "center":
        padded: str = f"{content_text:^{width}}"
    elif align == "right":
        padded = f"{content_text:>{width}}"
    else:
        padded = f"{content_text:<{width}}"

    attrs: list[str] = []
    if color is not None:
        attrs.append(f'foreground="{color}"')
    if bold:
        attrs.append('weight="bold"')

    attr_text: str = ""
    if attrs:
        attr_text = " " + " ".join(attrs)

    return f"<span{attr_text}>{escape(padded)}</span>"


def infer_widths(groups: list[AgendaGroup], now: datetime) -> ColumnWidths:
    entries: list[AgendaEntry] = []
    for group in groups:
        entries.extend(group.entries)

    return ColumnWidths(
        created=max(
            [len(Columns.CREATED.value)]
            + [len(entry.normalized_created_age(now)) for entry in entries]
        ),
        file=max(
            [len(Columns.FILE.value)]
            + [len(entry.normalized_path()) for entry in entries]
        ),
        offset=max(
            [len(Columns.OFFSET.value)]
            + [len(entry.normalized_offset(now)) for entry in entries]
        ),
        last_clocked=max(
            [len(Columns.LAST_CLOCKED.value)]
            + [len(entry.normalized_last_clocked(now)) for entry in entries]
        ),
        overall_time=max(
            [len(Columns.OVERALL_CLOCKED.value)]
            + [len(entry.normalized_overall_time()) for entry in entries]
        ),
        todo=max(
            [len(Columns.TODO_STATE.value)]
            + [len(entry.normalized_todo()) for entry in entries]
        ),
        priority=max(
            [len(Columns.PRIORITY.value)]
            + [len(entry.normalized_priority()) for entry in entries]
        ),
        effort=max(
            [len(Columns.EFFORT.value)]
            + [len(entry.normalized_effort()) for entry in entries]
        ),
    )


def format_header(widths: ColumnWidths) -> str:
    return " ".join(
        [
            make_cell(
                Columns.CREATED.value, widths.created, "right", HEADER_COLOR, True
            ),
            make_cell(Columns.FILE.value, widths.file, "right", HEADER_COLOR, True),
            make_cell(Columns.OFFSET.value, widths.offset, "right", HEADER_COLOR, True),
            make_cell(
                Columns.LAST_CLOCKED.value,
                widths.last_clocked,
                "right",
                HEADER_COLOR,
                True,
            ),
            make_cell(
                Columns.OVERALL_CLOCKED.value,
                widths.overall_time,
                "right",
                HEADER_COLOR,
                True,
            ),
            make_cell(
                Columns.TODO_STATE.value, widths.todo, "center", HEADER_COLOR, True
            ),
            make_cell(
                Columns.PRIORITY.value, widths.priority, "center", HEADER_COLOR, True
            ),
            make_cell(
                Columns.EFFORT.value, widths.effort, "center", HEADER_COLOR, True
            ),
        ]
    )


def format_group_header(header: str) -> str:
    return f'<span foreground="{GROUP_COLOR}" weight="bold">{escape(header)}</span>'


def format_entry(entry: AgendaEntry, widths: ColumnWidths, now: datetime) -> str:
    title = entry.normalized_title()
    tags = entry.normalized_tags()
    due = entry.effective_scheduled()

    title_and_tags_cell: str = f"<span>{escape(title)}</span>"
    if tags:
        title_and_tags_cell += f' <span foreground="{TAG_COLOR}">{escape(tags)}</span>'

    result = " ".join(
        [
            make_cell(
                text=entry.normalized_created_age(now),
                width=widths.created,
                align="right",
                color=MUTED_COLOR,
                bold=False,
            ),
            make_cell(
                text=entry.normalized_path(),
                width=widths.file,
                align="right",
                color=MUTED_COLOR,
                bold=False,
            ),
            make_cell(
                text=entry.normalized_offset(now),
                width=widths.offset,
                align="right",
                color=color_for_offset(due, now),
                bold=True,
            ),
            make_cell(
                text=entry.normalized_last_clocked(now),
                width=widths.last_clocked,
                align="right",
                color=MUTED_COLOR,
                bold=False,
            ),
            make_cell(
                text=entry.normalized_overall_time(),
                width=widths.overall_time,
                align="right",
                color=MUTED_COLOR,
                bold=False,
            ),
            make_cell(
                text=entry.normalized_todo(),
                width=widths.todo,
                align="center",
                color=color_for_todo(entry.normalized_todo()),
                bold=True,
            ),
            make_cell(
                text=entry.normalized_priority(),
                width=widths.priority,
                align="center",
                color=color_for_priority(entry.normalized_priority()),
                bold=True,
            ),
            make_cell(
                text=entry.normalized_effort(),
                width=widths.effort,
                align="center",
                color=MUTED_COLOR,
                bold=True,
            ),
            title_and_tags_cell,
        ]
    )

    match entry.normalized_priority():
        case "X" | "S":
            result = f'<span background="{PRIORITY_COLORS[entry.normalized_priority()]}66">{result}</span>'

    return result


def build_display_items(groups: list[AgendaGroup]) -> list[DisplayItem]:
    now = datetime.now().astimezone()
    widths = infer_widths(groups, now)

    items: list[DisplayItem] = []
    items.append(DisplayItem(display="", entry=None, selectable=False))
    items.append(
        DisplayItem(display=format_header(widths), entry=None, selectable=False)
    )

    for group in groups:
        items.append(
            DisplayItem(
                display=format_group_header(group.header or ""),
                entry=None,
                selectable=False,
            )
        )

        def is_ok(it: AgendaEntry) -> bool:
            es = it.effective_scheduled()
            if not es:
                return True

            elif it.scheduled and it.scheduled.repeat and 4 < (es - now_utc()).days:
                # Ignore repated tasks until 4 days in advance
                return False

            elif (
                (it.scheduled and not it.scheduled.repeat)
                or (it.deadline and not it.deadline.repeat)
            ) and 14 < (es - now_utc()).days:
                # Ignore other tasks until 2 weeks in advance unless it is a priority
                return it.subtree_priority in ["A", "X", "S"]

            else:
                return True

        filter_list = [it for it in group.entries if is_ok(it)]

        sorted_entries = sorted(
            filter_list,
            key=lambda entry: agenda_sort_key(entry, now),
        )

        for entry in sorted_entries:
            items.append(
                DisplayItem(
                    display=format_entry(entry, widths, now),
                    entry=entry,
                    selectable=True,
                )
            )

    return items


def run_rofi(items: list[DisplayItem]) -> AgendaEntry | None:
    rofi_input: str = "\n".join(item.display for item in items)
    Path("/tmp/debug.txt").write_text(rofi_input)
    nonselectable_rows: list[str] = [
        str(index) for index, item in enumerate(items) if not item.selectable
    ]

    proc: subprocess.CompletedProcess[str] = subprocess.run(
        [
            "rofi",
            "-dmenu",
            "-markup-rows",
            "-i",
            "-p",
            "Agenda",
            "-matching",
            "fuzzy",
            "-theme-str",
            ROFI_THEME,
            "-format",
            "i",
            "-a",
            ",".join(nonselectable_rows),
        ],
        input=rofi_input,
        text=True,
        capture_output=True,
        check=False,
    )

    if proc.returncode != 0:
        sys.exit(proc.returncode)

    selected_index_text: str = proc.stdout.strip()
    if not selected_index_text:
        return None

    selected_index: int = int(selected_index_text)
    if selected_index < 0 or selected_index >= len(items):
        return None

    selected_item: DisplayItem = items[selected_index]
    if not selected_item.selectable:
        return None

    return selected_item.entry

