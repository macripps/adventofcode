# Visualising more than grids

Proposal for growing `aoc.Viz` from "a char grid per frame" into something that
fits the other ~250 solutions in this repo. Nothing here is built yet.

## What the solutions look like

A survey of `src/main/scala/aoc2015` … `aoc2026` (246 days), by how the
solution holds its state rather than by what the puzzle says:

| Shape of the state | Days (approx.) | Examples | Covered today? |
|---|---|---|---|
| Dense char grid (`Array[Array[Char]]`, lines) | ~45 | 2023/10 pipes, 2024/6 guard, 2018/15 goblins, 2026/9 | yes: `viz.grid` |
| Sparse / unbounded points (`Set[Point]`, `Map[Point, _]`) | ~25 | 2022/14 sand, 2022/17 tetris, 2022/9 rope, 2022/23 elves, 2024/14 robots, 2021/25 | no: has to be converted to a padded array first, and bounds move |
| Huge-coordinate geometry (lines, polygons, diamonds) | ~10 | 2022/15 sensors, 2023/18 lagoon, 2025/9 tiles, 2018/23 nanobots, 2026/6 trilateration | yes: `viz.shapes` over a `viz.backdrop` |
| Graphs with named nodes | ~25 | 2022/16 valves, 2023/20 pulses, 2023/25 wire cut, 2024/23 LAN, 2024/24 adder, 2021/12 caves, 2025/11 reactor | no |
| State-space search (non-spatial states) | ~10 | 2022/19 blueprints, 2015/22 wizard, 2016/11 RTG, 2021/23 amphipods | no |
| Intervals / number lines | ~15 | 2023/5 seeds, 2016/20 firewall, 2025/5 ranges, 2023/19 workflows, 2021/22 cuboids | yes: `viz.ranges` |
| Circular lists | ~8 | 2018/9 marbles, 2020/23 crab cups, 2017/10 knot hash, 2017/17 spinlock, 2022/20 mixing, 2025/1 dial | yes: `viz.ring` |
| 1-D strips and strings | ~12 | 2024/9 disk blocks, 2018/5 polymer, 2016/16 dragon curve, 2015/10 look-and-say, 2026/8 | partly (a one-row grid) |
| Counts that explode (histograms) | ~6 | 2021/6 lanternfish, 2021/14 polymer pairs, 2024/11 stones | yes: `viz.bars` |
| Virtual machines (registers, memory, pc) | ~15 | 2019 intcode, 2017/18 duet, 2018/19 elf code, 2016/12 assembunny, 2024/17 | yes: `viz.table` (registers beside the program listing) |
| 3-D points | ~8 | 2022/18 droplet, 2023/22 bricks, 2021/19 scanners, 2020/17 cubes (3-D/4-D), 2025/8 junction boxes | no |
| Pure maths / one-shot | ~20 | 2015/4 MD5, 2020/13 buses (CRT), 2024/13 claws, 2023/6 races | not worth it |

Two things stand out:

1. **Sparse points are the biggest gap.** About 25 grid-like solutions hold the
   board as a `Set[Point]` with bounds that grow (falling sand, tetris, elves
   spreading out). `viz.grid` would need a converter on every call, and the
   viewer would have to cope with the grid changing size between frames.
2. **Most of the rest are "one picture plus some numbers".** Searches,
   simulations and VMs all have a few scalars worth plotting over time (frontier
   size, best so far, register values) even when their state has no natural
   picture.

## Proposed primitives

Every call updates a named **panel**; a kept frame is a snapshot of all panels.
The viewer lays panels out side by side (main picture large, others small).
Sampling, thinning, keyframes and the live server stay as they are; they work
on frames, not on what's in them.

```scala
// 1. Time series: recorded on EVERY call (not sampled), so charts are complete
//    even when frames are thinned. Cheapest and most widely useful.
viz.metric("frontier", queue.size)
viz.metric("best", best)

// 2. Sparse points, any bounds, coloured by layer. Viewer fits bounds per
//    frame (or to the union of all frames, so things don't jump).
viz.points(rocks, layer = "rock")
viz.points(sand, layer = "sand", highlight = Seq(current))

// 3. Geometry in real coordinates, for inputs too big to rasterise.
viz.shapes(Seq(Shape.Diamond(c, r), Shape.Poly(pts), Shape.Seg(a, b), Shape.Circle(c, r)))

// 4. Graphs: structure once, then cheap per-frame state.
viz.graph(nodes = valves.keys, edges = tunnels)        // laid out in the browser
viz.nodes(Map("AA" -> "visited", "DD" -> "current"))   // per frame
viz.edges(Seq("AA" -> "DD"))                           // highlighted path

// 5. Intervals on a shared axis (linear or log), one row per label.
viz.ranges(Seq("seeds" -> seedRanges, "soil" -> soilRanges))

// 6. Circular list with a cursor (drawn as a ring, or a window around it).
viz.ring(marbles, cursor = current)

// 7. Bars for counts that explode.
viz.bars(counts)  // Map[String, Long], log scale

// 8. Key/value table with change highlighting: VM registers, small states.
viz.table(Map("a" -> a, "b" -> b, "pc" -> pc))

// 9. 3-D points as voxels (isometric canvas, drag to rotate; no WebGL library).
viz.voxels(cubes, layer = "lava")
```

### Format

Today a frame is `{n, t, k, rows | d, label, hl}`. The change is a `p`
(panels) object keyed by panel name, each with a `kind` and its payload:

```json
{"n": 120, "t": 34, "label": "...",
 "p": {"main": {"kind": "points", "layers": {"rock": [[x,y],...]}},
       "frontier": {"kind": "metric"}}}
```

- **Grid** panels keep today's keyframe + delta encoding (they're the big ones).
- **Points** panels use per-layer add/remove deltas between keyframes.
- **Graph** structure is sent once per section; frames carry only node/edge state.
- **Metrics** are stored as a separate series per section, not inside frames,
  and the viewer draws them as sparklines with a cursor at the current frame.
- Everything else is small enough to snapshot whole.

Old recordings (no `p`) are read as a single `grid` panel, so existing
`.jsonl` files keep working.

## Suggested order

1. **`metric`. Done.** Charts beside the grid, or full-width when there's no
   grid; see the README. Metrics are a per-section series outside the frames
   (as proposed below), lined up with frames by a shared per-section clock.
2. **`points`. Done**, without the panel format: points are rasterised on
   record into the bounds seen so far, one reserved character per layer
   (`U+0100` + layer), so keyframes, deltas, thinning and seeking work
   unchanged. Keyframes carry a `pts` field (layer names, origin, scale).
   Bounds grow by half again when exceeded, so a steadily growing picture
   changes shape (and forces a keyframe) only logarithmically often; that took
   2022/17 from 28 MB to 4 MB. Follow-up: pictures where most cells change
   every frame (2022/23, about 2,500 elves) still cost about 12 bytes per
   changed cell. **Done differently:** recordings are now gzipped on disk and
   over HTTP, which shrinks them 5–12× (all recordings: 195 MB → 29 MB), more
   than run-length rows would have.
3. **`graph`. Done**, again without the panel format: the structure (nodes,
   labels, edges, directed) is a per-section side line like metrics, and each
   `viz.nodes` frame is a one-row grid with one cell per node (`U+0100` +
   state), the path carried in the ordered highlight list. Keyframes carry
   `graph.states`. The viewer lays out in the browser: force-directed with
   cell-binned repulsion for undirected graphs (started from pivot MDS, so
   meshes such as 2026/6's 41×41 square unfold instead of folding over
   themselves), layered for directed ones
   (pulled forward to their successors, and folded into bands when long and
   thin). Examples: 2021/12, 2024/23, 2024/24, 2026/6. 2023/25 (the wire cut) is the
   obvious next one now that the 2023 package builds again (see
   [future-work.md](future-work.md)). Format wart: structure lines and
   keyframes both use a `graph` key; the viewer tells them apart by
   `graph.nodes`, but a distinct key would be cleaner.
4. **`ring`, `bars`, `table`.** `ring` and `bars` are done: each frame carries its
   whole state in an `x` field (no deltas), since it's small. Examples: 2018/9,
   2020/23 (rings, read lazily so a million cups is fine), 2021/6, 2021/14 (bars,
   log scale when values span orders of magnitude). `table` is done too: named
   values with changes since the last frame marked, and an optional program listing
   with the current line. Its rows are by-name, so a call per instruction costs
   nothing measurable without `-viz`. Examples: 2016/12, 2024/17.
5. **`ranges`, `shapes`.** Done. `ranges` draws rows of inclusive intervals on
   a shared axis (fixed with `domain`); example 2016/20. `shapes` draws polygons,
   rectangles, diamonds, lines and dots in puzzle coordinates, fitted to the whole
   section so the view holds still, with a fixed `backdrop` sent once per section
   as side data beside the graph structures. Examples: 2023/18 (the lagoon
   traced), 2025/9 (candidate rectangles against the tile loop), 2022/15 part 1
   (sensor diamonds and the scan row). Skipped: 2023/5 part 2 and 2022/15 part 2,
   which credit other people's solutions.
6. **`voxels`.** Fewest days, most rendering work.

Pure-maths days are left out on purpose: there's nothing to step through.

## Open questions

- **Which call is a frame?** Settled: calls on the main picture make frames;
  calls on `viz.panel(name)` only update that panel, and the next kept frame
  carries every panel (frame field `p`, keyed by name, each sent whole). Runs
  with only panels use `viz.tick(label)`.
- **Panel layout.** Done automatically: the main picture keeps 62% of the width
  (or 60% of the height on a tall window) with zoom and pan, and panels share the
  rest, titled and fitted, each with its own hover. With no main picture they
  tile the canvas. Panels take bars, rings, tables, ranges, shapes (with a
  per-panel backdrop) and small grids; points, layers and graphs are main-only.
  Examples: 2023/22 (side view), 2024/20 (cheats by time saved), 2020/23 (the
  move). Revisit if a day needs two big zoomable pictures.
- **Intcode.** The 2019 machines mostly matter for what they *draw* (2019/11
  painting robot, 2019/13 breakout, 2019/15 droid map), which is `points`, plus
  a `table` for registers. A dedicated memory heat map is probably not worth it.
- **JavaScript libraries.** The viewer is one self-contained page with no
  libraries, so it works offline and in drag-and-drop replays. If a renderer
  outgrows hand-written code (most likely `voxels`, or the graph layouts on big
  graphs), libraries such as three.js, elkjs/dagre or d3-force can be fetched
  and bundled with `aspect_rules_js` (the repo already uses `aspect_bazel_lib`)
  into the resources jar beside `index.html`, keeping replays self-contained.

## Later-day puzzles

Big end-of-year puzzles make the best visualisations. Wired up so far, beyond
the primitive examples above:

| Day | What you see |
|---|---|
| 2020/20 Jurassic Jigsaw | tiles placed one by one in their chosen orientation, then the 8 orientations of the stitched image with the sea monsters highlighted |
| 2017/21 Fractal Art | each round's image split into blocks, every block swapped for its enhancement in turn, with a lit-pixels chart |
| 2022/22 Monkey Map | the walk across the cube net as a trail of facing arrows, with a wrap count |
| 2026/4 barcode | each candidate period: the barcode folded at that width, with the first clash highlighted |
| 2015/18 lights | Game of Life for 100 generations, stuck corners highlighted in part 2, lights-on chart |
| 2021/20 trench map | the image enhanced in place over its final extent, the infinite background flipping between lit and dark |
| 2021/25 sea cucumbers | the east and south herds jamming into diagonal bands until gridlock, with moves-per-step charts |
| 2016/24 air ducts | every A* path between pairs of numbered spots, then each shorter visiting order as a whole route |
| 2023/21 step counter | part 1's parity checkerboard; part 2's flood across the tiled garden as a growing diamond (`viz.layers`) |
| 2023/23 long walk | every hike the part 1 DFS completes, with the longest so far and a stack-size chart (part 2 is too slow to record) |
| 2024/20 race condition | the racer's trail along the track, with the cheat exits worth taking from each position |
| 2017/22 virus carrier | infected (and, in part 2, weakened/flagged) nodes spreading around the carrier. Part 2 is 10M bursts: record with `-viz.frames=2000` (25 s, 48 MB; the default 10,000 takes 2 min and 107 MB) |
| 2020/24 hex tiles | each flip, then 100 days of the hex Game of Life on a staggered lattice, with a black-tiles chart |
| 2023/22 sand slabs | front (x, z) and side (y, z) views of the tower: bricks landing pass by pass, then for each brick the cascade its removal would cause |

Days with a Python solution in the repo (`git ls-files '*.py'`) are skipped:
their Scala is likely not the version that worked.

Candidates still to do:

- 2018/17 reservoir: deliberately left alone, since it's still being solved.
- 2018/18, 2018/20, 2018/22 and 2019/18, 2019/20, 2019/24 aren't in the repo.
