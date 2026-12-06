# aoc26

advent of code 2026

## run a day

```sh
cabal run aoc26 -- 1
```

the runner prints part a, then part b.
use `cabal build` to compile without running.

inputs are cached as `input/dayNN`.
to download missing inputs,
put `session=<your-token>` on one line in `COOKIE_SECRET` at the project root.
git ignores the cache and cookie file.

## add a day

```sh
./scripts/new-day [day]
```

the script creates and registers `app/Days/Day02.hs` from
[`scripts/day.hs`](scripts/day.hs) without overwriting existing days.
fill in the placeholders before running the new day.
keep `Days.DayNN` in the template’s module declaration when customizing it.
