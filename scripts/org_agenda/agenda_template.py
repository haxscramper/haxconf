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

TYPST_AGENDA_TEMPLATE: str = Path(__file__).with_suffix(".typ").read_text()

def assign_typst_event_lanes(events: list[dict]) -> None:
    """Give overlapping events separate horizontal lanes within each day."""
    for day in range(7):
        day_events = sorted(
            (event for event in events if event["day"] == day),
            key=lambda event: (event["offset"], event["minutes"]),
        )
        cluster: list[dict] = []
        lane_ends: list[float] = []

        def finish_cluster() -> None:
            for event in cluster:
                event["lanes"] = len(lane_ends)

        for event in day_events:
            start = event["offset"]

            if lane_ends and start >= max(lane_ends):
                finish_cluster()
                cluster = []
                lane_ends = []

            lane = next(
                (index for index, end in enumerate(lane_ends) if end <= start),
                len(lane_ends),
            )
            end = start + event["minutes"]

            if lane == len(lane_ends):
                lane_ends.append(end)
            else:
                lane_ends[lane] = end

            event["lane"] = lane
            cluster.append(event)

        finish_cluster()





def write_typst_agenda(
    groups: list[AgendaGroup],
    output: Path = Path("/tmp/agenda.typ"),
) -> None:
    now = datetime.now().astimezone()
    monday = now.date() - timedelta(days=now.weekday())
    sunday = monday + timedelta(days=6)
    iso_year, week_number, _ = monday.isocalendar()
    total_weeks = datetime(iso_year, 12, 28).isocalendar().week

    events: list[dict] = []
    task_groups: list[dict] = []

    for group in groups:
        rows: list[dict] = []

        for entry in sorted(
            group.entries,
            key=lambda entry: agenda_sort_key(entry, now),
        ):
            due = entry.effective_scheduled()
            start = due.astimezone(now.tzinfo) if due is not None else None
            duration = entry.effort if entry.effort is not None else 30

            if duration <= 0:
                raise ValueError(
                    f"Event effort must be positive: {entry.normalized_title()!r}"
                )

            # Wall-clock minutes within the current Monday–Sunday week.
            # Events must fit entirely into one day's displayed 08:00–24:00
            # window; other entries remain visible in the task table.
            day = (start.date() - monday).days if start is not None else -1
            start_minutes = (
                start.hour * 60 + start.minute + start.second / 60
                if start is not None
                else -1
            )
            fits_calendar = (
                start is not None
                and 0 <= day < 7
                and start_minutes >= 8 * 60
                and start_minutes + duration <= 24 * 60
            )

            if fits_calendar:
                end_minutes = start_minutes + duration
                end_hour, end_minute = divmod(int(end_minutes), 60)
                events.append(
                    {
                        "day": day,
                        "offset": start_minutes - 8 * 60,
                        "minutes": duration,
                        "time": (f"{start:%H:%M}–{end_hour:02}:{end_minute:02}"),
                        "title": entry.normalized_title(),
                        "file": entry.normalized_path(),
                        "todo": entry.normalized_todo(),
                        "priority": entry.normalized_priority(),
                        "tags": entry.normalized_tags(),
                    }
                )
                continue

            if start is None:
                offset_color = "muted"
            elif start < now:
                offset_color = "offset_overdue"
            elif start.date() == now.date():
                offset_color = "offset_today"
            else:
                offset_color = "offset_future"

            rows.append(
                {
                    "created": entry.normalized_created_age(now),
                    "file": entry.normalized_path(),
                    "offset": entry.normalized_offset(now),
                    "offset_color": offset_color,
                    "last_clocked": entry.normalized_last_clocked(now),
                    "overall_time": entry.normalized_overall_time(),
                    "todo": entry.normalized_todo(),
                    "priority": entry.normalized_priority(),
                    "effort": (
                        f"{duration // 60}:{duration % 60:02}"
                        if entry.effort is not None
                        else ""
                    ),
                    "title": entry.normalized_title(),
                    "tags": entry.normalized_tags(),
                }
            )

        if rows:
            task_groups.append(
                {
                    "header": group.header or "Tasks",
                    "rows": rows,
                }
            )

    assign_typst_event_lanes(events)

    day_names = ("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
    data = {
        "theme": TYPST_THEME,
        "title": (
            f"Week {week_number}/{total_weeks} [{monday:%d-%m}]--[{sunday:%d-%m}]"
        ),
        "days": [
            f"{name} {(monday + timedelta(days=index)):%d}"
            for index, name in enumerate(day_names)
        ],
        "events": events,
        "groups": task_groups,
    }

    # Encode the JSON as a Typst string literal. User-provided titles and tags
    # are decoded as data, never interpreted as Typst source.
    encoded_data = json.dumps(
        json.dumps(data, ensure_ascii=False),
        ensure_ascii=False,
    )
    output.write_text(
        TYPST_AGENDA_TEMPLATE.replace("__AGENDA_DATA__", encoded_data),
        encoding="utf-8",
    )
