# adventofcode
Source code for the Advent Of Code

## Puzzle inputs

Inputs are fetched automatically by Bazel the first time a day is built.
Give it your session cookie in one of these ways:

```bash
export AOC_SESSION=<your session cookie>   # or
echo '<your session cookie>' > ~/.aoc_session
```

Without a session, inputs that aren't already cached are written as empty files
so the build still works.

Days are listed per year in [`MODULE.bazel`](MODULE.bazel) (`aoc_inputs.year(...)`);
add the new day there once it unlocks.

| Setting | Env var / file | Default |
| --- | --- | --- |
| Session cookie | `AOC_SESSION` or `~/.aoc_session` | none |
| User-Agent contact | `AOC_CONTACT` or `~/.aoc_contact` | none |
| Minimum gap between requests | `AOC_THROTTLE_SECONDS` | 180 |
| Cache location | `$XDG_CACHE_HOME/aoc_inputs` | `~/.cache/aoc_inputs` |

## Observability

Each run sends traces, metrics and logs over OTLP to a local stack defined in
[`docker-compose.yaml`](docker-compose.yaml):

```bash
docker compose up -d
```

Then open <http://localhost:3000>: the **Advent of Code** dashboard is the home
page, with run counts, failing tests, execution time per part (latest run and
across runs), JVM heap and CPU, answers, test results, all logs, and recent and
failed traces, filterable by year and day.

| Service | Role | Port |
| --- | --- | --- |
| OpenTelemetry Collector | Receives OTLP (and Zipkin) and routes each signal | 4317, 4318, 9411 |
| Tempo | Traces | internal |
| Prometheus | Metrics (OTLP receiver) | 9090 |
| Loki | Logs | internal |
| Grafana | Dashboards and Explore, no login | 3000 |

Grafana's data sources, their links (trace → logs, log line → trace) and
dashboards are provisioned from
[`observability/`](observability). Edit a dashboard in the UI, then export its JSON
over the file in `observability/grafana/dashboards/` to keep the change.

What each run records ([`Telemetry.scala`](src/main/scala/aoc/Telemetry.scala),
[`NewDay.scala`](src/main/scala/aoc/NewDay.scala)):

- **Traces:** one per run. Under it are `parse_input` and, for each part, a
  `tests` span with one span per test case (expected and actual values) and an
  `execute` span. The part span carries the answer, and failures and exceptions
  mark spans as errors. Use `trace("name") { ... }` in a solution to add spans.
- **Metrics:** `aoc_part_duration_seconds` and `aoc_part_tests` (passed and
  failed) for the latest run of each part, plus JVM memory, CPU, GC and threads.
- **Logs:** everything logged through logback, linked to the active trace.

Every signal is labelled with `aoc.year` and `aoc.day`. If the stack isn't
running, each run prints a few one-line export errors; set
`OTEL_SDK_DISABLED=true` to turn telemetry off. Other standard `OTEL_*`
variables (such as `OTEL_EXPORTER_OTLP_ENDPOINT`) work too.

## Visualisation

Solutions can show a grid in the browser as it changes. Call `viz.grid` as
often as you like, for example on every step of a search:

```scala
viz.grid(grid, label = s"steps $steps", highlight = Seq(next))
```

Then run the day with `-viz`:

```bash
bazel run //src/main/scala/aoc2026:Day9 -- -viz
```

The viewer opens at <http://localhost:8099> and follows the run live. Pipe
characters (`-|F7LJ` and box-drawing characters) are drawn as lines, `#` as
walls, `.` as dots, and any other character as a letter. You can scrub back and
forth, play at different speeds, zoom with the scroll wheel, drag to pan, and
double-click to fit.

The **Colour** menu picks how cells are coloured:

- **By joined piece** (the default for pipe grids): every run of connected
  pipe gets its own colour, and when two runs join they share one, so you can
  watch pieces grow and merge.
- **By change** (the default for other grids): cells the solution changed are
  coloured differently from the cells it started with, and the latest changes
  stand out.

### Sparse points

For a board held as a set of points rather than an array, such as a
`Set[Point]` whose bounds grow, use `viz.points`, or `viz.layers` for several
kinds of point:

```scala
viz.points(elves)
viz.layers(Seq("rock" -> rocks, "falling" -> block), label = s"rock $n")
```

They take `Point`, `LongPoint`, `(Int, Int)` or `(Long, Long)`. Each layer gets
its own colour and a line in the legend, with later layers drawn on top, and
hovering shows the real coordinates. Within a part the view only grows: when
points land outside it, it grows by half again in that direction, so a rising
tower or a spreading crowd zooms out smoothly instead of jumping. Spreads too
big to draw cell by cell (coordinates in the millions) are binned so the
picture stays under about a million cells; the tooltip then shows each cell's
range. The screen's y-axis points down, so flip y for puzzles where up is
positive (`pts.view.map(p => (p.x, -p.y))`). 2022 days 17 and 23 are wired up
as examples.

### Graphs

For puzzles about named nodes (valves, caves, gates, computers), describe the
graph once per part, then offer node states as the solution runs:

```scala
viz.graph(caves.keys, tunnels)                        // edges as (from, to) pairs
viz.nodes(visited.map(_ -> "visited").toMap + (here -> "current"), path = route)
```

Each state name gets a colour and a legend entry, and `path` is drawn along
the edges in order. `graph` also takes `directed = true` (laid out in layers,
inputs first) and `labels` shown beside node names, such as each gate's
operation. Undirected graphs get a force layout. Hover over a node for its
name, label, state and degree. 2021 day 12 (cave paths), 2026 day 6 (walking in from the corners of a square mesh), 2024 day 23 (the LAN
clique search) and 2024 day 24 (checking the adder's gates) are wired up as
examples.

### Rings and bars

Circular lists and counts get their own pictures:

```scala
viz.ring(LazyList.iterate(current)(next), total = size)   // current item at the top
viz.bars((0 to 8).map(t => s"timer $t" -> fish(t).toDouble), highlight = Seq("timer 0"))
```

`ring` reads only the first 120 items, so a lazy view over a million cups is
fine; `total` says how big the ring really is, and the rest is shown as a gap.
`highlight` takes indices into the items. `bars` switches to a log scale when the
values span more than three orders of magnitude. Hover for values. 2018 day 9
(marbles), 2020 day 23 (crab cups), 2021 day 6 (lanternfish) and 2021 day 14
(polymer pairs) are wired up as examples.

### Tables

For a virtual machine, or any small set of named values:

```scala
viz.table(Seq("a" -> a, "b" -> b, "pc" -> pc), listing = program, at = pc)
```

Values that changed since the previous frame are drawn in orange, and the
listing (if given) is shown beside the table with the current line marked. The
rows are only read for frames that are kept, so calling `table` on every
instruction is cheap. 2016 day 12 (assembunny) and 2024 day 17 (the 3-bit
computer, and part 2's digit-by-digit search) are wired up as examples.

### Ranges and shapes

For intervals on a number line, one row per name:

```scala
viz.ranges(Seq("rules" -> rules, "allowed" -> gaps), domain = Some((0L, 4294967295L)))
```

For geometry too big for a grid, in puzzle coordinates (y down):

```scala
import aoc.Viz.Shape
viz.backdrop(sensors.map { case (s, r) => Shape.Diamond(s.x, s.y, r, "sensor range") })
viz.shapes(Seq(Shape.Line(x0, y, x, y, "scanned"), Shape.Dot(x, y, "scan")), highlight = Seq("scan"))
```

`Shape` has `Poly`, `Rect`, `Diamond`, `Line` and `Dot`, each with a layer name
that picks its colour. The `backdrop` is sent once per section and drawn faintly
behind every frame; the view fits the whole section and can be zoomed and
panned. Both `ranges` and `shapes` take their rows by-name, so they cost nothing
without `-viz`. 2016 day 20 (firewall rules), 2023 day 18 (the lagoon), 2025 day
9 (rectangles inside the tile loop) and 2022 day 15 part 1 (sensors) are wired up
as examples.

### Panels

To show more than one picture, put the extras in named side panels:

```scala
viz.panel("registers").table(Seq("a" -> a, "pc" -> pc))
viz.panel("side view").grid(side)
viz.grid(front, s"step $n")   // the main picture: this call makes the frame
```

Panel calls don't make frames; the next frame on the main picture carries every
panel's latest state (read only then, so it's cheap to update them often). Use
`viz.tick(label)` if everything is in panels. Panels take `bars`, `ring`,
`table`, `ranges`, `shapes` (each panel can have its own `backdrop`) and small
`grid`s; points and graphs only go on the main picture. The main picture keeps
zoom and pan; panels sit beside it (or below on a tall window), each fitted to
its space. 2023 day 22 (side view), 2024 day 20 (cheats by time saved) and 2020
day 23 (each move) are wired up as examples.

### Camera

A solution can point the viewer's camera at part of a grid or points picture:

```scala
viz.focus(0, 0, size - 1, size - 1, cut = true) // a new picture: jump to it whole
viz.layers(cells, "level 9", path)
viz.focus(x0, y0, x1, y1)                       // fly in to one block
viz.layers(cells, "level 9: into a block", path)
```

The focus rides on every frame offered after it, until `viz.unfocus()` or the
next section. Stepping between neighbouring frames, the viewer flies from one
focus to the next; `cut` jumps instead, for when the picture itself changes.
Zooming or panning by hand takes over the camera (`f` or a double-click hands
it back), and "Zoom to focus" in the footer (or `z`) switches between the
focus and the whole picture. 2026 day 12 zooms down the levels of the workshop
along the shortest path.

### Charts

For anything that isn't a grid, or alongside one, `viz.metric` charts a number
over time:

```scala
viz.metric("queue", queue.size)
viz.metric("best so far", best)
```

Each name gets a sparkline in a panel beside the grid, with a cursor at the
frame on screen and the value at that point. Click a chart to jump to the frame
there. A run with charts but no grid shows them full-width, so searches and
simulations with no picture still show something. 2026 day 6 charts its BFS
queue this way.

Unlike frames, every `metric` call is kept. A long series is merged into
buckets that keep their min, max and last value, so each stays under 1,024
points and a spike is never lost; the shaded band shows a bucket's range.

`viz` does nothing without `-viz`, and it's off during tests unless you add `-viz.tests`. Each part
starts a new section. Frames are sampled by call count, not by time, so they
are evenly spaced through the work however fast it runs. By default every call
is kept until a part has 10,000 frames; then every other frame is merged away
and every second call is kept from then on, and so on. A short run is recorded
step by step, and a long one becomes an even fast-forward: a 1.6-million-step
search on a 10×10 test grid came out as 6,433 frames (one every 256 steps) in
about 1 MB. The position line shows which step each frame came from. Each frame
stores only the cells that changed.

| Flag | Default | |
| --- | --- | --- |
| `-viz` | off | Record and serve |
| `-viz.every` | 0 | Keep every Nth `viz.grid` call; `0` keeps them all, thinning evenly to stay within `-viz.frames` |
| `-viz.frames` | 10000 | Most frames kept per part when `-viz.every` is 0 |
| `-viz.port` | 8099 | Viewer port; `0` picks a free one |
| `-viz.hold` | true | Keep serving after the run until Ctrl-C |
| `-viz.open` | true | Open the viewer in the browser |
| `-viz.tests` | false | Also record each test case, as its own part (`part 2 test 1`); handy when a test fails, since a part whose tests fail isn't run |

Each run is also saved to `viz/<year>-day<day>.jsonl.gz` (gitignored; gzip
shrinks recordings 5–12×). To watch it again:

```bash
bazel run //src/main/scala/aoc:viz -- viz/2026-day9.jsonl.gz
```

The viewer shows one part at a time: the slider, counter and play cover the
current part, and the Part picker (or PageUp / PageDown) switches between them.

To bookmark a moment, such as the end of each round, call `viz.mark` after the
frame:

```scala
viz.grid(next, s"round $round")
viz.mark(s"round $round")
```

It records the latest state as a frame of its own, even if sampling skipped
it, and thinning keeps it (unless a part has more bookmarks than a quarter of
its frames). The viewer draws a tick under the slider for each bookmark in the
part, lists them in the Bookmark picker, and jumps between them with its
buttons or `[` / `]`. 2017 day 21 marks each round, and 2016 day 24 marks the
end of its path search and its best route.

You can also drop the file onto an open viewer page. Older plain `.jsonl`
recordings still replay, and naming one that has since been gzipped finds the
`.gz`. Big recordings can be trimmed with `-viz.frames`: 2017 day 22's
10 million bursts record in 25 seconds with `-viz.frames=2000`, against 2
minutes at the default.

The code is in [`Viz.scala`](src/main/scala/aoc/Viz.scala) and the viewer page
in [`src/main/resources/aoc/viz/index.html`](src/main/resources/aoc/viz/index.html).. Under
`bazel run` the server reads the page from the source tree on every load, so
edits to it show when you reload the browser, without restarting the run.

## Automation

This repo does follow the automation guidelines on the
[/r/adventofcode](https://www.reddit.com/r/adventofcode) community wiki
(<https://www.reddit.com/r/adventofcode/wiki/faqs/automation>). Specifically:

* Outbound calls are throttled to at most one every 3 minutes (180 seconds) in
  [`_throttle`](tools/build_rules/aoc_inputs.bzl#L78). The throttle is shared
  across years through a timestamp and lock in the cache directory, so it holds
  even when Bazel fetches several years in parallel. Days that aren't unlocked
  yet are not retried, and nothing is polled.
* Once inputs are downloaded, they are cached locally in `~/.cache/aoc_inputs`
  ([`_fetch_day`](tools/build_rules/aoc_inputs.bzl#L117)), so each input is
  requested once per machine, even after `bazel clean --expunge` or a change to
  a year's list of days.
  * If you suspect your input is corrupted, you can manually request a fresh
    copy by deleting it from the cache and re-fetching that year:
    `rm ~/.cache/aoc_inputs/<year>/day<n>.input && bazel fetch --force --repo=@aoc_inputs_<year>`
* The `User-Agent` header in [`_USER_AGENT`](tools/build_rules/aoc_inputs.bzl#L28)
  names this repo. Set `AOC_CONTACT` or `~/.aoc_contact` to add yourself as the
  contact, which is sent as `github.com/macripps/adventofcode by <contact>`.
* Puzzle inputs are not committed to the repo: `*.input` is in [`.gitignore`](.gitignore).
