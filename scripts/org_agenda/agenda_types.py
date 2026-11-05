import enum
from dataclasses import dataclass
from datetime import datetime
from enum import StrEnum
from pathlib import Path

from beartype.typing import Annotated, Literal
from pydantic import BaseModel, ConfigDict, Field, field_validator

from org_agenda.agenda_utils import *


class TimestampWithRepeat(BaseModel):
    timestamp: datetime | None = None
    repeat: str | None = None

    @field_validator("timestamp", mode="before")
    @classmethod
    def _parse_timestamp(cls, value: str | datetime | None) -> datetime | None:
        return parse_timestamp(value)


class ExprType(StrEnum):
    CALL = "Call"
    LIST = "List"
    SYMBOL = "Symbol"
    NUMBER = "Number"
    STRING = "String"


class CallExpr(BaseModel):
    type: Literal[ExprType.CALL] = ExprType.CALL
    value: str
    args: list["Expr"] = Field(default_factory=list)


class ListExpr(BaseModel):
    type: Literal[ExprType.LIST] = ExprType.LIST
    args: list["Expr"] = Field(default_factory=list)


class SymbolExpr(BaseModel):
    type: Literal[ExprType.SYMBOL] = ExprType.SYMBOL
    value: str


class NumberExpr(BaseModel):
    type: Literal[ExprType.NUMBER] = ExprType.NUMBER
    value: int | float


class StringExpr(BaseModel):
    type: Literal[ExprType.STRING] = ExprType.STRING
    value: str


type Expr = Annotated[
    CallExpr | ListExpr | SymbolExpr | NumberExpr | StringExpr,
    Field(discriminator="type"),
]


CallExpr.model_rebuild()
ListExpr.model_rebuild()


class DiaryTimestamp(BaseModel):
    model_config = ConfigDict(populate_by_name=True)

    active: bool
    expr: Expr = Field(alias="Expr")


class AgendaEntry(BaseModel):
    model_config = ConfigDict(populate_by_name=True)

    title: str | None = None
    created: TimestampWithRepeat | None = None
    deadline: TimestampWithRepeat | None = None
    scheduled: TimestampWithRepeat | None = None
    effort: int | None = None
    last_repeat: TimestampWithRepeat | None = Field(default=None, alias="last-repeat")
    last_clocked_in: datetime | None = Field(default=None, alias="last-clocked-in")
    overall_time: int | None = Field(default=None, alias="overall-time")
    todo_state: str | None = Field(default=None, alias="todo-state")
    subtree_priority: str | None = Field(default=None, alias="subtree-priority")
    subtree_tags: list[str] | None = Field(default=None, alias="subtree-tags")
    file: str = ""
    subtree_path: list[str] | None = Field(default=None, alias="subtree-path")
    subtree_line: int | None = Field(default=None, alias="subtree-line")
    diary_timestamps: list[DiaryTimestamp] = Field(
        default_factory=list,
        alias="diary-timestamps",
    )

    def is_diary(self) -> bool:
        return 0 < len(self.diary_timestamps)

    @field_validator("diary_timestamps", mode="before")
    @classmethod
    def normalize_diary_timestamps(cls, value: object) -> object:
        if isinstance(value, dict) and not value:
            return []
        return value


    @field_validator("last_clocked_in", mode="before")
    @classmethod
    def _parse_last_clocked(cls, value: str | datetime | None) -> datetime | None:
        return parse_timestamp(value)

    @field_validator("effort", mode="before")
    @classmethod
    def _parse_effort(cls, value: str | None) -> datetime | None:
        if value:
            hours, minutes = value.split(":")
            return int(hours) * 60 + int(minutes)

        else:
            return None

    def normalized_tags(self) -> str:
        return " ".join(self.subtree_tags or [])

    def normalized_todo(self) -> str:
        return self.todo_state or ""

    def normalized_priority(self) -> str:
        return self.subtree_priority or ""

    def normalized_effort_int(self) -> int:
        return self.effort or 0

    def normalized_effort(self) -> str:
        if self.effort:
            return f"{self.effort // 60}:{self.effort % 60}"

        else:
            return ""

    def normalized_title(self) -> str:
        return self.title or ""

    def normalized_path(self) -> str:
        return Path(self.file).name

    def normalized_created_age(self, now: datetime) -> str:
        created_timestamp = self.created.timestamp if self.created else None
        return format_relative_time(created_timestamp, now)

    def normalized_last_clocked(self, now: datetime) -> str:
        return format_relative_time(self.last_clocked_in, now)

    def normalized_overall_time(self) -> str:
        return format_overall_time(self.overall_time)

    def effective_scheduled(self) -> datetime | None:
        if self.scheduled is None or self.scheduled.timestamp is None:
            if self.deadline and self.deadline.timestamp:
                return self.deadline.timestamp

            else:
                return None

        if not self.scheduled.repeat:
            return self.scheduled.timestamp

        interval = repeat_to_timedelta(self.scheduled.repeat)
        anchor = (
            self.last_repeat.timestamp
            if self.last_repeat and self.last_repeat.timestamp
            else self.scheduled.timestamp
        )
        return anchor + interval

    def normalized_offset(self, now: datetime) -> str:
        due = self.effective_scheduled()
        if due is None:
            return ""
        due_local = due.astimezone(now.tzinfo)
        delta_hours = (due_local - now).total_seconds() / 3600.0
        return format_offset(delta_hours)

    def sort_reference_time(self) -> datetime:
        if self.last_clocked_in is not None:
            return self.last_clocked_in
        if self.created and self.created.timestamp:
            return self.created.timestamp
        return datetime.fromtimestamp(0, tz=now_utc().tzinfo)

    def is_due_today_or_overdue(self, now: datetime) -> bool:
        due = self.effective_scheduled()
        if due is None:
            return False
        due_local = due.astimezone(now.tzinfo)
        end_of_today = now.replace(hour=23, minute=59, second=59, microsecond=999999)
        return due_local <= end_of_today


class AgendaGroup(BaseModel):
    header: str | None = None
    entries: list[AgendaEntry] = Field(default_factory=list)

    @field_validator("entries", mode="before")
    @classmethod
    def _entries_none_to_empty(cls, value):
        return [] if value is None else value


@dataclass(frozen=True)
class ColumnWidths:
    created: int
    file: int
    offset: int
    last_clocked: int
    overall_time: int
    todo: int
    priority: int
    effort: int


@dataclass(frozen=True)
class DisplayItem:
    display: str
    entry: AgendaEntry | None
    selectable: bool


class Columns(str, enum.Enum):
    CREATED = "CREATED"
    FILE = "path"
    OFFSET = "ΔSCH"
    LAST_CLOCKED = "L-CLOCKED"
    OVERALL_CLOCKED = "TIME"
    TODO_STATE = "TODO"
    PRIORITY = "[#]"
    EFFORT = "EEE"


def agenda_sort_key(
    entry: AgendaEntry,
    now: datetime,
) -> tuple[int, int, int, int, float]:
    priority_rank = {  # type: ignore
        "X": 1,
        "S": 2,
        "A": 3,
        "B": 4,
        "C": 5,
        "D": 6,
        "E": 7,
        "F": 8,
    }.get(entry.subtree_priority, 9)

    match entry.todo_state:
        case "WIP":
            todo_rank = 0
        case "TODO":
            todo_rank = 1
        case "NEXT":
            todo_rank = 2
        case "PAUSED":
            todo_rank = 4
        case _:
            todo_rank = 3

    due = entry.effective_scheduled()
    if due is not None:
        due_ts = due.astimezone(now.tzinfo).timestamp()
        if entry.is_due_today_or_overdue(now):
            return (
                priority_rank,
                todo_rank,
                0,
                entry.normalized_effort_int(),
                due_ts,
            )

    reference_ts = entry.sort_reference_time().astimezone(now.tzinfo).timestamp()
    return (
        priority_rank,
        todo_rank,
        1,
        entry.normalized_effort_int(),
        -reference_ts,
    )
