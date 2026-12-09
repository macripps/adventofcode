# Future work

## ~~Finish moving old solutions onto `aoc.NewDay`~~ (done)

Every solution class already extended `NewDay`, but a few still relied on the
old `aoc.Day` class, so the 2015, 2020 and 2023 packages didn't build. Fixed:

- `NewDay` has an `inputGroups(input)` helper (blank-line groups), which
  2020/4, 2020/6, 2020/22, 2023/5 and 2023/8 used.
- 2015/22 used the old class's `debug` Boolean; it now reads `NewDay`'s
  `debug()` flag.
- 2015/12 imports spray-json, which was never declared in `MODULE.bazel`; it's
  now declared (`io.spray:spray-json_2.13:1.3.6`) and in the 2015 package's deps.
- The old `aoc.Day` class and its only user, the `AdventOfCode` runner
  (`//src/main/scala/aoc:AdventOfCode`, which looped over an empty list of
  days), are deleted.

`bazel build //...` succeeds and `bazel test //...` passes all 248 tests.

This also unblocks 2023/25 (the wire-cutting graph, whose comment says "Draw
graph in dot") as an example for `viz.graph`.
