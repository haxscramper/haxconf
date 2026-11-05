import calendar
import operator
from datetime import date, datetime, time, timedelta

from beartype import beartype
from beartype.typing import Any, Iterator
from org_agenda.agenda_types import (
    AgendaEntry,
    CallExpr,
    Expr,
    ListExpr,
    NumberExpr,
    StringExpr,
    SymbolExpr,
    TimestampWithRepeat,
)


def truth(value: Any) -> bool:
    return (
        value is not None
        and value is not False
        and not (isinstance(value, list) and not value)
    )


def integer(value: Any, context: str) -> int:
    if type(value) is not int:
        raise ValueError(f"{context}: expected an integer, got {value!r}")
    return value


def gregorian(value: Any, context: str) -> date:
    match value:
        case [month, day, year]:
            return date(
                integer(year, context),
                integer(month, context),
                integer(day, context),
            )
        case _:
            raise ValueError(
                f"{context}: expected a Gregorian date [month, day, year], "
                f"got {value!r}"
            )


def component_matches(pattern: Any, actual: int) -> bool:
    match pattern:
        case True:
            return True
        case int() if type(pattern) is int:
            return pattern == actual
        case list():
            return any(component_matches(item, actual) for item in pattern)
        case _:
            raise ValueError(
                f"diary-date: expected an integer, t, or a list of those "
                f"for a date component, got {pattern!r}"
            )


def evaluate(expr: Expr, current: date) -> Any:
    match expr:
        case NumberExpr(value=value) | StringExpr(value=value):
            return value

        case SymbolExpr(value="date"):
            return [current.month, current.day, current.year]

        case SymbolExpr(value="t"):
            return True

        case SymbolExpr(value="nil"):
            return None

        case SymbolExpr(value=name):
            raise ValueError(
                f"Unsupported diary symbol {name!r}; expected date, t, or nil"
            )

        case ListExpr(args=args):
            return [evaluate(arg, current) for arg in args]

        case CallExpr(value=name, args=args):
            match name:
                case "and":
                    result: Any = True
                    for arg in args:
                        result = evaluate(arg, current)
                        if not truth(result):
                            return result
                    return result

                case "or":
                    for arg in args:
                        result = evaluate(arg, current)
                        if truth(result):
                            return result
                    return None

                case "if":
                    match args:
                        case [condition, consequent]:
                            if truth(evaluate(condition, current)):
                                return evaluate(consequent, current)
                            return None
                        case [condition, consequent, alternative]:
                            branch = (
                                consequent
                                if truth(evaluate(condition, current))
                                else alternative
                            )
                            return evaluate(branch, current)
                        case _:
                            raise ValueError(
                                f"Diary function 'if' expects 2 or 3 arguments, "
                                f"got {len(args)}"
                            )

            values = [evaluate(arg, current) for arg in args]

            match name, values:
                case (("not" | "null"), [value]):
                    return not truth(value)

                case "list", _:
                    return values

                case (("car" | "cdr"), [None | []]):
                    return None

                case "car", [list() as items]:
                    return items[0]

                case "cdr", [list() as items]:
                    return items[1:] or None

                case (("memq" | "member"), [_, None]):
                    return None

                case (("memq" | "member"), [value, list() as items]):
                    for index, item in enumerate(items):
                        if value == item:
                            return items[index:]
                    return None

                case (("=" | "eq" | "equal"), [left, right]):
                    return left == right

                case "/=", [left, right]:
                    return left != right

                case "<", [left, right]:
                    return left < right

                case "<=", [left, right]:
                    return left <= right

                case ">", [left, right]:
                    return right < left

                case ">=", [left, right]:
                    return right <= left

                case "+", _:
                    return sum(values)

                case "-", [value]:
                    return -value

                case "-", [first, *rest] if rest:
                    result = first
                    for value in rest:
                        result -= value
                    return result

                case "*", _:
                    result = 1
                    for value in values:
                        result *= value
                    return result

                case "mod", [left, right]:
                    return operator.mod(left, right)

                case "1+", [value]:
                    return value + 1

                case "1-", [value]:
                    return value - 1

                case "calendar-day-of-week", [value]:
                    return (gregorian(value, name).weekday() + 1) % 7

                case "calendar-extract-month", [value]:
                    return gregorian(value, name).month

                case "calendar-extract-day", [value]:
                    return gregorian(value, name).day

                case "calendar-extract-year", [value]:
                    return gregorian(value, name).year

                case "calendar-absolute-from-gregorian", [value]:
                    return gregorian(value, name).toordinal()

                case "calendar-gregorian-from-absolute", [value]:
                    converted = date.fromordinal(integer(value, name))
                    return [converted.month, converted.day, converted.year]

                case "calendar-leap-year-p", [year]:
                    return calendar.isleap(integer(year, name))

                case "calendar-last-day-of-month", [month, year]:
                    return calendar.monthrange(
                        integer(year, name),
                        integer(month, name),
                    )[1]

                case "diary-date", [month, day]:
                    return component_matches(
                        month, current.month
                    ) and component_matches(day, current.day)

                case "diary-date", [month, day, year]:
                    return (
                        component_matches(month, current.month)
                        and component_matches(day, current.day)
                        and component_matches(year, current.year)
                    )

                case "diary-block", [m1, d1, y1, m2, d2, y2]:
                    first = gregorian([m1, d1, y1], name)
                    last = gregorian([m2, d2, y2], name)
                    return first <= current <= last

                case "diary-cyclic", [interval, month, day, year]:
                    interval = integer(interval, name)
                    if interval <= 0:
                        raise ValueError(
                            f"diary-cyclic: interval must be positive, got {interval}"
                        )
                    first = gregorian([month, day, year], name)
                    return first <= current and (current - first).days % interval == 0

                case "diary-anniversary", [month, day, year]:
                    first = gregorian([month, day, year], name)
                    anniversary_day = first.day
                    if (
                        first.month == 2
                        and first.day == 29
                        and not calendar.isleap(current.year)
                    ):
                        anniversary_day = 28
                    return (
                        first.year <= current.year
                        and current.month == first.month
                        and current.day == anniversary_day
                    )

                case "diary-float", [month, weekday, occurrence]:
                    weekday = integer(weekday, name)
                    occurrence = integer(occurrence, name)
                    if not 0 <= weekday <= 6 or occurrence == 0:
                        raise ValueError(
                            f"diary-float: expected weekday 0..6 and a "
                            f"nonzero occurrence, got {weekday=}, {occurrence=}"
                        )

                    if not component_matches(month, current.month):
                        return False

                    if (current.weekday() + 1) % 7 != weekday:
                        return False

                    if 0 < occurrence:
                        return (current.day - 1) // 7 + 1 == occurrence

                    last_day = calendar.monthrange(current.year, current.month)[1]
                    return (last_day - current.day) // 7 + 1 == -occurrence

                case _:
                    raise ValueError(
                        f"Unsupported diary call {name!r} with arguments "
                        f"{values!r}: unknown function or unsupported signature"
                    )


@beartype
def expand_agenda_entry(
    entry: AgendaEntry,
    begin: datetime,
    end: datetime,
) -> Iterator[AgendaEntry]:

    if not entry.is_diary():
        yield entry
        return

    """Yield one copy per matching date in [begin, end), preserving scheduled time.
    Without active diary expressions, match only the existing scheduled date.
    """
    if (begin.tzinfo is None) != (end.tzinfo is None):
        raise ValueError(
            f"Range endpoints must have matching timezone awareness: "
            f"begin={begin!r}, end={end!r}"
        )

    if end < begin:
        raise ValueError(
            f"Range end {end!r} precedes begin {begin!r}; expected begin <= end"
        )

    scheduled = entry.scheduled.timestamp if entry.scheduled else None
    if scheduled is not None:
        if (scheduled.tzinfo is None) != (begin.tzinfo is None):
            raise ValueError(
                f"Scheduled timestamp {scheduled!r} and range begin {begin!r} "
                f"must have matching timezone awareness"
            )
        if begin.tzinfo is not None:
            scheduled = scheduled.astimezone(begin.tzinfo)

    scheduled_time = time()
    if scheduled is not None and (
        scheduled.hour,
        scheduled.minute,
        scheduled.second,
    ) != (0, 0, 0):
        scheduled_time = scheduled.time()

    expressions = [item.expr for item in entry.diary_timestamps if item.active]

    current = begin.date()
    while current <= end.date():
        matches = (
            any(truth(evaluate(expr, current)) for expr in expressions)
            if expressions
            else scheduled is not None and current == scheduled.date()
        )

        if matches:
            occurrence = datetime.combine(
                current,
                scheduled_time,
                tzinfo=begin.tzinfo,
            )
            if begin <= occurrence < end:
                result = entry.model_copy(deep=True)
                result.scheduled = TimestampWithRepeat(timestamp=occurrence)
                yield result

        if current == end.date():
            break
        current += timedelta(days=1)
