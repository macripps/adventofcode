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
