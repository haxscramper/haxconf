#!/usr/bin/env python

ROFI_THEME: str = """
* {
  font: "Iosevka 12";
}
window {
  location: center;
  anchor: center;
  x-offset: 0px;
  y-offset: 0px;
  width: 70%;
  height: 95%;
}
listview {
  lines: 20;
  columns: 1;
  fixed-height: false;
  dynamic: true;
}
element-text {
  markup: true;
}
"""

TODO_COLORS: dict[str, str] = {
    "TODO": "#e06c75",
    "NEXT": "#61afef",
    "WIP": "#98c379",
    "PAUSED": "#e5c07b",
    "BLOCKED": "#be5046",
    "DONE": "#56b6c2",
    "CANCELLED": "#5c6370",
}

PRIORITY_COLORS: dict[str, str] = {
    "A": "#F0DFAF",
    "B": "#FD971F",
    "C": "#66D9EF",
    "D": "#A1EFE4",
    "E": "#A6E22E",
    "F": "#AE81FF",
    "S": "#FD5FF0",
    "X": "#FF3131",
}

TAG_COLOR: str = "#6c7086"
DEFAULT_TODO_COLOR: str = "#abb2bf"
DEFAULT_PRIORITY_COLOR: str = "#7f848e"
HEADER_COLOR: str = "#89b4fa"
GROUP_COLOR: str = "#cba6f7"
MUTED_COLOR: str = "#9399b2"

OFFSET_RED: str = "#f38ba8"
OFFSET_ORANGE: str = "#fab387"
OFFSET_YELLOW: str = "#f9e2af"
OFFSET_GREEN_BRIGHT: str = "#a6e3a1"
OFFSET_GREEN_MEDIUM: str = "#74c77f"
OFFSET_GREEN_DARK: str = "#4da561"
OFFSET_CYAN: str = "#89dceb"

FRACTION_SYMBOLS: list[tuple[float, str]] = [
    (1.0, "⅟"),
    (0.0, "⁰"),
    (0.25, "¼"),
    (0.5, "½"),
    (0.75, "¾"),
    (0.33, "⅓"),
    (0.66, "⅔"),
    (0.2, "⅕"),
    (0.4, "⅖"),
    (0.6, "⅗"),
    (0.8, "⅘"),
    (0.16, "⅙"),
    (0.83, "⅚"),
]

TYPST_THEME: dict[str, object] = {
    "background": "#FFFFFF",
    "foreground": "#243044",
    "muted": "#64748B",
    "header": "#193858",
    "group": "#69418C",
    "grid_hour": "#A8B6C6",
    "grid_half": "#CFD7E1",
    "grid_quarter": "#E6EBF1",
    "event_background": "#EDF4FA",
    "event_border": "#7695B4",
    "todo": {
        "TODO": "#A83440",
        "NEXT": "#2465A5",
        "WIP": "#347448",
        "PAUSED": "#8A651C",
        "BLOCKED": "#A34132",
        "DONE": "#267780",
        "CANCELLED": "#737B87",
    },
    "priority": {
        "A": "#876718",
        "B": "#A65A16",
        "C": "#24788B",
        "D": "#28776D",
        "E": "#557624",
        "F": "#7453A5",
        "S": "#9C398C",
        "X": "#B42332",
    },
    "priority_background": {
        "S": "#F6E9F3",
        "X": "#FBE8EB",
    },
    "offset_overdue": "#AE3040",
    "offset_today": "#946815",
    "offset_future": "#28724E",
}

