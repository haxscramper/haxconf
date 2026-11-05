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

from org_agenda.agenda_config import *

def parse_timestamp(value: str | datetime | None) -> datetime | None:
    if value is None or value == "":
        return None
    if isinstance(value, datetime):
        return value
    return datetime.strptime(value, "%Y-%m-%dT%H:%M:%S%z")


def format_relative_time(dt: datetime | None, now: datetime) -> str:
    if dt is None:
        return ""

    total_seconds: int = max(0, int((now - dt).total_seconds()))
    minutes_total, _ = divmod(total_seconds, 60)
    hours_total, minutes = divmod(minutes_total, 60)
    days_total, hours = divmod(hours_total, 24)

    years, rem_days = divmod(days_total, 365)
    months, days = divmod(rem_days, 30)

    parts: list[str] = []
    units: list[tuple[int, str]] = [
        (years, "y"),
        (months, "m"),
        (days, "d"),
        (hours, "h"),
        (minutes, "m"),
    ]

    for value, suffix in units:
        if value != 0:
            parts.append(f"{value}{suffix}")
        if len(parts) == 2:
            break

    if not parts:
        return "0m"

    return " ".join(parts)


def format_overall_time(minutes_total: int | None) -> str:
    total: int = minutes_total or 0
    hours, minutes = divmod(total, 60)
    if hours == 0 and minutes == 0:
        return ""
    return f"{hours:02}:{minutes:02}"


def repeat_to_timedelta(repeat: str) -> timedelta:
    match = re.fullmatch(r"\+\+(\d+)([hdwmy])", repeat)
    if match is None:
        raise ValueError(f"Unsupported repeat format: {repeat}")

    amount = int(match.group(1))
    unit = match.group(2)

    if unit == "h":
        return timedelta(hours=amount)
    if unit == "d":
        return timedelta(days=amount)
    if unit == "w":
        return timedelta(weeks=amount)
    if unit == "m":
        return timedelta(days=30 * amount)
    if unit == "y":
        return timedelta(days=365 * amount)

    raise ValueError(f"Unsupported repeat unit: {unit}")


def format_offset(delta_hours: float) -> str:
    sign = "-" if delta_hours < 0 else "+"
    absolute_hours = abs(delta_hours)

    if absolute_hours >= 24 * 7:
        weeks = math.floor(absolute_hours / (24 * 7))
        return f"{sign}{weeks}w"

    whole = math.floor(absolute_hours)
    frac = absolute_hours - whole
    symbol = min(FRACTION_SYMBOLS, key=lambda it: abs(it[0] - frac))[1]
    return f"{sign}{whole}{symbol}"


def color_for_offset(due: datetime | None, now: datetime) -> str:
    if due is None:
        return MUTED_COLOR

    due_local = due.astimezone(now.tzinfo)
    delta_seconds = (due_local - now).total_seconds()
    end_of_today = now.replace(hour=23, minute=59, second=59, microsecond=999999)

    if delta_seconds < -24 * 3600:
        return OFFSET_RED
    if delta_seconds < 0:
        return OFFSET_ORANGE
    if due_local <= end_of_today:
        return OFFSET_YELLOW
    if delta_seconds <= 24 * 3600:
        return OFFSET_GREEN_BRIGHT
    if delta_seconds <= 48 * 3600:
        return OFFSET_GREEN_MEDIUM
    if delta_seconds <= 72 * 3600:
        return OFFSET_GREEN_DARK
    return OFFSET_CYAN

def now_utc() -> datetime:
    return datetime.now().astimezone().astimezone()


def color_for_todo(state: str | None) -> str:
    return TODO_COLORS.get(state or "", DEFAULT_TODO_COLOR)


def color_for_priority(priority: str | None) -> str:
    return PRIORITY_COLORS.get(priority or "", DEFAULT_PRIORITY_COLOR)

