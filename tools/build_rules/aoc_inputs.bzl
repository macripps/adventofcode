"""Repository rule and module extension for fetching AoC puzzle inputs.

Creates one external repo per year: @aoc_inputs_{year}//:day{n}.input

Settings (env var, else dotfile in $HOME):
  AOC_SESSION / ~/.aoc_session   session cookie used to download inputs
  AOC_CONTACT / ~/.aoc_contact   optional contact appended to the User-Agent
  AOC_THROTTLE_SECONDS           minimum gap between requests (default 180)

Inputs are kept in a persistent cache, $XDG_CACHE_HOME/aoc_inputs or
~/.cache/aoc_inputs, laid out as <year>/day<n>.input. Each input is downloaded
once and served from the cache afterwards, even after `bazel clean --expunge`
or a change to a year's list of days. To download one again, delete the cached
file and run `bazel fetch --force --repo=@aoc_inputs_<year>`.

All downloads, across every year, go through one throttle (a timestamp and a
lock in the cache directory), so requests are at least AOC_THROTTLE_SECONDS
apart even when Bazel fetches several years in parallel.

A day that cannot be downloaded (not yet unlocked, expired session, network
error) becomes an empty file with a warning, is not cached, and is retried the
next time the repo is fetched.

No sha256 is pinned: inputs differ per account, so there is no fixed checksum
to record in the repo.
"""

_USER_AGENT = "github.com/macripps/adventofcode"
_DEFAULT_THROTTLE_SECONDS = 180

# Waits until at least $2 seconds have passed since the last request recorded
# in cache dir $1, then records "now". The lock serialises concurrent fetches;
# a lock left behind by a killed fetch is broken after interval + 120 seconds.
_THROTTLE_SCRIPT = """
dir="$1"; interval="$2"
lock="$dir/.lock"; stamp="$dir/.last_request"
mkdir -p "$dir"
waited=0
while ! mkdir "$lock" 2>/dev/null; do
  sleep 1
  waited=$((waited + 1))
  if [ "$waited" -gt $((interval + 120)) ]; then rmdir "$lock" 2>/dev/null; waited=0; fi
done
trap 'rmdir "$lock" 2>/dev/null' EXIT
trap 'exit 1' INT TERM
last=$(cat "$stamp" 2>/dev/null || echo 0)
delay=$((last + interval - $(date +%s)))
if [ "$delay" -gt 0 ]; then sleep "$delay"; fi
date +%s > "$stamp"
"""

def _read_setting(ctx, env_var, dotfile):
    """Returns env_var's value, else the contents of ~/<dotfile>, else ""."""
    value = ctx.getenv(env_var, "")
    if value:
        return value.strip()

    home = ctx.getenv("HOME", "")
    if not home:
        return ""
    path = ctx.path(home + "/" + dotfile)

    # Watch even if missing, so creating the file later triggers a re-fetch.
    ctx.watch(path)
    if not path.exists:
        return ""
    return ctx.read(path, watch = "no").strip()

def _cache_dir(ctx):
    base = ctx.getenv("XDG_CACHE_HOME", "")
    if not base:
        home = ctx.getenv("HOME", "")
        if not home:
            return None
        base = home + "/.cache"
    return ctx.path(base + "/aoc_inputs")

def _throttle(ctx, cache_dir, interval, label):
    ctx.report_progress("Waiting for request slot (%ss throttle) before %s" % (interval, label))
    result = ctx.execute(
        ["sh", "-c", _THROTTLE_SCRIPT, "sh", str(cache_dir), str(interval)],
        timeout = 24 * 60 * 60,
    )
    if result.return_code != 0:
        fail("aoc_inputs: throttle failed: %s" % result.stderr)

def _download(ctx, year, day, filename, session, user_agent):
    ctx.report_progress("Downloading %s day %s input" % (year, day))
    result = ctx.download(
        url = "https://adventofcode.com/%s/day/%s/input" % (year, day),
        output = filename,
        headers = {
            "Cookie": ["session=%s" % session],
            "User-Agent": [user_agent],
        },
        allow_fail = True,
    )
    return result.success

def _aoc_year_inputs_impl(ctx):
    year = ctx.attr.year
    session = _read_setting(ctx, "AOC_SESSION", ".aoc_session")
    contact = _read_setting(ctx, "AOC_CONTACT", ".aoc_contact")
    user_agent = _USER_AGENT + (" by " + contact if contact else "")
    interval = int(ctx.getenv("AOC_THROTTLE_SECONDS", str(_DEFAULT_THROTTLE_SECONDS)))
    cache_dir = _cache_dir(ctx)

    exported = []
    for day in ctx.attr.days:
        filename = "day%s.input" % day
        exported.append(filename)
        cached = cache_dir.get_child(str(year), filename) if cache_dir else None
        _fetch_day(ctx, year, day, filename, cached, cache_dir, session, user_agent, interval)

    ctx.file("BUILD.bazel", "exports_files(%s)\n" % repr(exported))

def _fetch_day(ctx, year, day, filename, cached, cache_dir, session, user_agent, interval):
    if cached and cached.exists:
        # Watched so that deleting or editing the cached file re-fetches this
        # repo. Files written during this fetch are deliberately not watched:
        # Bazel records the state it saw when the command started, so it would
        # remember them as missing.
        ctx.file(filename, ctx.read(cached, watch = "yes"), executable = False)
        return

    if not session:
        print("aoc_inputs_%s: day %s not cached and no AOC_SESSION or ~/.aoc_session; writing empty input." % (year, day))
        ctx.file(filename, "", executable = False)
        return

    if cache_dir:
        _throttle(ctx, cache_dir, interval, "%s day %s" % (year, day))
    if not _download(ctx, year, day, filename, session, user_agent):
        print("aoc_inputs_%s: failed to download day %s (locked or session expired?); writing empty input." % (year, day))
        ctx.file(filename, "", executable = False)
        return

    if cached:
        result = ctx.execute([
            "sh",
            "-c",
            'mkdir -p "$(dirname "$2")" && cp "$1" "$2.tmp" && mv "$2.tmp" "$2"',
            "sh",
            str(ctx.path(filename)),
            str(cached),
        ])
        if result.return_code != 0:
            print("aoc_inputs_%s: could not cache day %s: %s" % (year, day, result.stderr))

_aoc_year_inputs = repository_rule(
    implementation = _aoc_year_inputs_impl,
    attrs = {
        "year": attr.int(mandatory = True),
        "days": attr.int_list(mandatory = True),
    },
)

_year_tag = tag_class(attrs = {
    "year": attr.int(mandatory = True),
    "days": attr.int_list(mandatory = True),
})

def _aoc_inputs_ext_impl(mctx):
    for mod in mctx.modules:
        for tag in mod.tags.year:
            _aoc_year_inputs(
                name = "aoc_inputs_%s" % tag.year,
                year = tag.year,
                days = tag.days,
            )

aoc_inputs_ext = module_extension(
    implementation = _aoc_inputs_ext_impl,
    tag_classes = {"year": _year_tag},
)
