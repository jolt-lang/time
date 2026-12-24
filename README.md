# jolt-lang/time

Date and time for [jolt](https://github.com/jolt-lang/jolt) via
[juxt/tick](https://github.com/juxt/tick).

The library provides the `java.time.*` surface (`Instant`, `LocalDate`,
`ZonedDateTime`, `Duration`, `DateTimeFormatter`, …) as a pure-Clojure host
shim, then pulls tick and cljc.java-time through `deps.edn` to expose tick's
idiomatic Clojure API on top. Requiring it installs the shim and gives you the
tick API. Needs jolt v0.8.35 or newer.

## Use

```clojure
;; deps.edn
{:deps {io.github.jolt-lang/time {:git/url "https://github.com/jolt-lang/time.git"
                                  :git/sha "126d9b9dcc2fad104f83d11a445585b28c58be0d"}}}
```

```clojure
(require '[tick.core :as t])
(t/now)
(t/>> (t/date "2020-01-01") (t/new-period 3 :months))
```

## Native libraries and time zones

This library declares no shared libraries of its own — there is no
`:jolt/native` entry in `deps.edn`, and nothing extra to install. It runs on
jolt's built-in host primitives.

Named IANA zones (`America/New_York`, `Europe/Paris`, …) have their offset
resolved by the core `jolt.host/tz-offset-seconds` primitive, which the jolt
host implements over libc. If that primitive is unavailable, those zones fall
back to a built-in DST rule table covering the US, EU, AU, and NZ families.
Fixed offsets (`Z`, `+05:30`) resolve purely in Clojure and never touch libc.

`ZoneId/systemDefault` is the machine's zone (`TZ`, else the `/etc/localtime`
link, else `/etc/timezone`). Loading the library also registers that lookup as
jolt core's default zone provider, so `TimeZone/getDefault` and a zone-less
`SimpleDateFormat` name the same zone. With jolt after 0.8.23 (jolt-lang/jolt#1490) core finds the machine's
zone itself and the provider only agrees with it; before that, core answered
`TZ` or UTC until this library loaded.

## Locales

Locale data (month and day names, localized patterns, number and currency
symbols, display names) is measured from JDK 21 and covers the bundled
locales: ROOT, en, de, fr, es, it, ja, ko, nl, pt, ru and zh (Simplified, and
Traditional for Taiwan and Hong Kong, with the Simplified styles of Singapore,
Hong Kong and Macao), with the countries of those languages. A locale outside
them reads its language's data, then ROOT's. Time-zone names come in the same
languages and countries; any other language prints the English ones.
`SimpleDateFormat` prints and parses them too (`z`, `zzzz`) with jolt after 0.8.35. Unicode locale
extensions (`-u-ca-japanese`, the `ja_JP_JP` and `th_TH_TH` compatibility
locales) are not modelled.

## Test

```
jolt -M:test
```

Runs tick's own suite plus the migrated jolt `java.time` cases. tick, spec.alpha,
and the time-literals data-reader glue are vendored under `vendor/` so the gate
is self-contained.

## Releasing

`CHANGELOG.md` lists changes under `## [Unreleased]` as they merge. To cut a
release:

1. In a PR, move those entries under a new `## [X.Y.Z] - YYYY-MM-DD` heading,
   leave `## [Unreleased]` empty above it, and merge.
2. Tag the merge commit on main and push the tag:
   `git tag -a vX.Y.Z -m vX.Y.Z <sha> && git push origin vX.Y.Z`.

The tag runs `.github/workflows/release.yml`: the checks run against the
tagged commit, the tag is checked to be on main, and a GitHub release is
published with that version's changelog section as its notes. The
[cascade](https://github.com/jolt-lang/ci-builds) also tags this repo when it
moves a jolt-lang pin; a tag with no changelog section gets GitHub's generated
notes instead. A tag that fails makes no release. Fix forward and tag the next
version.
