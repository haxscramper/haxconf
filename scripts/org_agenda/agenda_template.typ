#let data = json(bytes(__AGENDA_DATA__))
#let theme = data.theme

#set page(
  width: 594mm,
  height: auto,
  margin: 15mm,
  fill: rgb(theme.background),
)
#set text(size: 9pt, fill: rgb(theme.foreground))
#set par(leading: 0.4em)

#let state-color(state) = rgb(
  theme.todo.at(state, default: theme.muted),
)
#let priority-color(priority) = rgb(
  theme.priority.at(priority, default: theme.muted),
)
#let priority-fill(priority, fallback) = rgb(
  theme.priority_background.at(priority, default: fallback),
)

#align(center)[
  #text(size: 22pt, weight: "bold", fill: rgb(theme.header), data.title)
]

#v(5mm)

#let calendar-width = 564mm
#let calendar-height = 320mm
#let time-gutter = 17mm
#let day-width = (calendar-width - time-gutter) / 7

#grid(
  columns: (time-gutter,) + (day-width,) * 7,
  align: center,
  [],
  ..data.days.map(day => text(
    size: 12pt,
    weight: "bold",
    fill: rgb(theme.header),
    day,
  )),
)

#v(4mm)

#block(width: calendar-width, height: calendar-height)[
  // Quarter-hour lines, with stronger half-hour and hourly lines.
  #for marker in range(65) {
    let y = calendar-height * marker / 64
    let hour = calc.rem(marker, 4) == 0
    let half = calc.rem(marker, 2) == 0
    let color = if hour {
      theme.grid_hour
    } else if half {
      theme.grid_half
    } else {
      theme.grid_quarter
    }
    let thickness = if hour { 0.6pt } else if half { 0.35pt } else { 0.2pt }

    place(
      top + left,
      dx: time-gutter,
      dy: y,
      line(
        length: calendar-width - time-gutter,
        stroke: thickness + rgb(color),
      ),
    )

    let label = if hour {
      str(8 + calc.floor(marker / 4)) + ":00"
    } else if half {
      "30"
    } else if calc.rem(marker, 4) == 1 {
      "15"
    } else {
      "45"
    }

    place(
      top + left,
      dy: y - 1.6mm,
      box(
        width: time-gutter - 2mm,
        align(right, text(
          size: if hour { 9pt } else if half { 7pt } else { 5.5pt },
          fill: rgb(theme.muted),
          label,
        )),
      ),
    )
  }

  #for day in range(8) {
    place(
      top + left,
      dx: time-gutter + day-width * day,
      line(
        angle: 90deg,
        length: calendar-height,
        stroke: 0.4pt + rgb(theme.grid_hour),
      ),
    )
  }

  #for event in data.events {
    if "agenda##no_task_list" in event.tags {
      continue
    }

    let lane-width = day-width / event.lanes
    let event-width = lane-width - 1.2mm
    let event-height = calendar-height * event.minutes / 960 - 0.6mm
    let border = if event.priority == "" {
      rgb(theme.event_border)
    } else {
      priority-color(event.priority)
    }

    place(
      top + left,
      dx: time-gutter + day-width * event.day + lane-width * event.lane + 0.6mm,
      dy: calendar-height * event.offset / 960 + 0.3mm,
      block(
        width: event-width,
        height: event-height,
        inset: (x: 1.2mm, y: 0.5mm),
        radius: 1mm,
        stroke: 0.5pt + border,
        fill: priority-fill(event.priority, theme.event_background),
        clip: true,
      )[
        #set text(size: 7pt)
        #text(
          size: 6.5pt,
          fill: rgb(theme.muted),
          event.time + " · " + event.file,
        )
        #linebreak()
        #if event.todo != "" {
          text(
            weight: "bold",
            fill: state-color(event.todo),
            event.todo + " ",
          )
        }
        #if event.priority != "" {
          text(
            weight: "bold",
            fill: priority-color(event.priority),
            "[#" + event.priority + "] ",
          )
        }
        #text(weight: "bold", event.title)
        #if event.tags != "" {
          linebreak()
          text(size: 6.5pt, fill: rgb(theme.muted), event.tags)
        }
      ],
    )
  }
]

#v(8mm)
#text(size: 16pt, weight: "bold", fill: rgb(theme.header), "Tasks")
#v(3mm)

#let cells = ()
#let headers = (
  "CREATED",
  "FILE",
  "ΔSCH",
  "L-CLOCKED",
  "TIME",
  "TODO",
  "[#]",
  "EFFORT",
  "TASK",
)

#for header in headers {
  cells.push(table.cell(
    fill: rgb(theme.event_background),
    text(weight: "bold", fill: rgb(theme.header), header),
  ))
}

#for group in data.groups {
  cells.push(table.cell(
    colspan: 9,
    fill: rgb(theme.event_background),
    text(weight: "bold", fill: rgb(theme.group), group.header),
  ))

  for row in group.rows {
    let fill = priority-fill(row.priority, theme.background)
    let muted(value) = text(fill: rgb(theme.muted), value)

    let values = (
      muted(row.created),
      muted(row.file),
      text(fill: rgb(theme.at(row.offset_color)), row.offset),
      muted(row.last_clocked),
      muted(row.overall_time),
      text(weight: "bold", fill: state-color(row.todo), row.todo),
      text(weight: "bold", fill: priority-color(row.priority), row.priority),
      muted(row.effort),
      [
        #text(row.title)
        #if row.tags != "" {
          text(fill: rgb(theme.muted), "  " + row.tags)
        }
      ],
    )

    for value in values {
      cells.push(table.cell(fill: fill, value))
    }
  }
}

#if data.groups.len() > 0 {
  block(breakable: false)[
    #set text(size: 8pt)
    #table(
      columns: (auto, auto, auto, auto, auto, auto, auto, auto, 1fr),
      align: (right, right, right, right, right, center, center, center, left),
      inset: (x: 4pt, y: 3pt),
      stroke: (x: none, y: 0.3pt + rgb(theme.grid_quarter)),
      ..cells,
    )
  ]
} else {
  text(fill: rgb(theme.muted), "No tasks outside the calendar.")
}
