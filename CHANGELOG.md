# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.1.2] - 2027-01-01

### Fixed

- `LocalDate.atStartOfDay` with a `ZoneId` returns a `ZonedDateTime` and loads `jolt.time.zoned` on demand, so a program that names only `LocalDate` or `jolt.time.zones` no longer gets a `LocalDateTime` with the zone ignored.

## [0.1.1] - 2026-12-31

### Changed

- `:jolt/provides` is split across `jolt.time.zone-offset`, `jolt.time.zones`, `jolt.time.zoned`, `jolt.time.locale` and `jolt.time.fmt`, so code that names only a lightweight class such as `ZoneOffset` no longer loads the whole timezone and formatting stack.
- `ZoneOffset` moves to `jolt.time.zone-offset`. `jolt.time.zones` and `jolt.time` still export every `ZoneOffset` helper.

## [0.1.0] - 2026-12-31

### Changed

- The README's dependency example uses `<latest sha>` instead of a pinned commit. There are no code changes since 0.0.26.

## [0.0.26] - 2026-12-29

### Fixed

- `now` of `Instant`, `LocalDate`, `LocalTime`, `LocalDateTime`, `ZonedDateTime`, `OffsetDateTime` and `OffsetTime` reads a program's own `Clock`, a `proxy` of the class, and so do `Clock/offset` and `Clock/tick` over one. They read the wall clock.
- Those, with an argument, take only a `Clock` or a `ZoneId` (`Instant/now` only a `Clock`), and `Clock/offset` and `Clock/tick` only a `Clock`, with the JDK's exceptions for nil and for anything else. nil used to stand for no argument, a string was read as a zone id, and any other value could be taken for the wall clock.

## [0.0.25] - 2026-12-24

### Fixed

- `Year/parse` reads one to nine digits with an optional sign, such as `"0"`, `"123"`, `"12345"`, `"-123"` and `"+2024"`, as the JDK does. Loading this library narrowed it to four digits.
- `isBefore`, `isAfter` and `isEqual` of `ZonedDateTime`, `OffsetDateTime` and `OffsetTime` refuse a value of another class with a `ClassCastException`, and nil with a `NullPointerException`, as the JDK does. A `ZonedDateTime` compared with an `OffsetDateTime` or an `Instant` used to answer; convert both to one type first, with `toInstant` for example.
- `MonthDay/parse` refuses a day its month doesn't have, such as `"--02-30"`.

## [0.0.24] - 2026-12-22

### Fixed

- `TimeZone.getDisplayName`, `TimeZone/SHORT` and `TimeZone/LONG` work in a program that names only `java.util.TimeZone`, with jolt after 0.8.35. `TimeZone` is core's class, so nothing loaded this library and the calls were missing until something else, such as `ZoneId`, did. `deps.edn` now claims those members (jolt#2421). On an older jolt, `(require 'jolt.time)` first.

## [0.0.23] - 2026-12-16

### Added

- Time-zone names in German, French, Spanish, Italian, Japanese, Korean, Dutch, Portuguese, Russian and Chinese. `z`, `zzzz`, `v` and `vvvv` print and parse them, with a country's own where they differ (`fr-CA`, `pt-PT`, `es-MX`, `en-AU`). Chinese is Simplified for `zh`, `zh-CN`, `zh-SG` and `zh-Hans`, Traditional for `zh-TW`, `zh-HK`, `zh-MO` and `zh-Hant`. They were English in every locale, and still are in a language this library has no text for.
- Traditional Chinese names, eras, quarters, day periods and localized date and time styles. `zh-TW` and `zh-HK` read the Simplified ones.
- `SimpleDateFormat` prints and parses the same zone names, and takes its AM/PM, era and week rules from the locale, with jolt after 0.8.35.
- The date and time styles of Simplified Chinese in Singapore (`zh-SG`), Hong Kong (`zh-Hans-HK`) and Macao (`zh-Hans-MO`), and the currency symbols of the last two.
- `ZoneId.getDisplayName` answers the zone's name; it returned the id. `ZoneOffset` and `java.util.TimeZone` have `getDisplayName` too.

### Fixed

- `z` reads only short zone names and `zzzz` only full ones. Each read both.
- A zone name that is also an id, such as `CET`, parses to the name's zone, `Europe/Paris`.
- `appendZoneText` with `TextStyle/NARROW` prints the zone's id.
- A `Clock` is an `InstantSource`.
- The zone `Zulu` was taken for the offset `Z`: `z` and `zzzz` printed its id, and a `ZonedDateTime` in it printed without it.
- `ZoneId/of` and `ZoneOffset/of` say what is wrong with an id in the JDK's words, and `ZoneId/of ""` is a `DateTimeException`.

## [0.0.22] - 2026-12-16

### Added

- All of `DateTimeFormatterBuilder`: `parseDefaulting`, `appendValueReduced`, `appendFraction`, `appendText` with a map, `appendOffset`, `padNext`, `optionalStart`/`optionalEnd`, `parseLenient`, `parseCaseInsensitive` and the rest.
- `withResolverStyle`, `withResolverFields`, `withZone`, `parse` with a `ParsePosition`, `parseBest`, and a `TemporalAccessor` from `parse` with no type given.
- Every pattern letter the JDK has, era, quarter, day period, week-based and localized zone letters included, with the text of each bundled locale. Every ISO and RFC constant.
- `ZoneRules` `getValidOffsets`, `getStandardOffset`, `isDaylightSavings` and `getDaylightSavings`; `OffsetTime` arithmetic, fields and adjusters; `Clock` `withZone`, `tickMillis`, `tickSeconds` and `tickMinutes`; `SignStyle`; `Locale/setDefault`.

### Changed

- Requires jolt v0.8.35 or newer, the oldest this is tested on.
- A formatter's `toString` is the JDK's (`Value(YearOfEra,4,19,EXCEEDS_PAD)'-'...`), not its pattern.
- A parse is resolved as the JDK's `SMART` style does unless the formatter says otherwise, so text the JDK refuses throws `DateTimeParseException` with its message. A pattern with a date and no time no longer reads as midnight UTC: use `parseDefaulting`.
- Parsing with a numeric pattern is up to 30% faster, and `ofPattern` keeps the patterns it was last given.

### Fixed

- `ZonedDateTime` arithmetic follows the clocks. Adding days or months finds the new date's offset, adding hours moves the instant, and an overlap keeps the offset it had. The offset used to stay what it was across a daylight saving change.
- Equal `OffsetDateTime`s have the same offset as well as the same instant.
- `ZonedDateTime/of`, `OffsetDateTime/of` and `OffsetTime/of` check their fields.
- A fixed clock keeps its nanoseconds. Clocks compare and print as the JDK's do.
- Parsing with a pattern that names the month or the day of week (`MMM`, `MMMM`, `EEE`, `EEEE`) reads the name. `DateTimeFormatter/RFC_1123_DATE_TIME` used to answer a date in the year -1 for any HTTP date.

## [0.0.21] - 2026-12-09

### Changed

- OffsetDateTime `now` and `toString` are about 3x faster, and `parse` about 11x faster (#43).

## [0.0.20] - 2026-12-01

### Fixed

- Formatting a pattern with `[...]` optional sections prints the section only when the value has every field it names, so `HH:mm:ss[.SSSSSS]` no longer prints a literal `[`.
- Parsing a pattern with `[...]` optional sections takes the section when the input starts that way and skips it otherwise. `13:00:00.123456` used to parse as `13:00:00.023456`.

## [0.0.19] - 2026-11-26

### Added

- `LocalDate/ofInstant` and `LocalTime/ofInstant`.

## [0.0.18] - 2026-11-17

### Changed

- `ZoneId/of` returns a `ZoneOffset` for `Z` and signed offset ids, so `instance? ZoneOffset` tells offsets from named zones as on the JVM (#35).

### Fixed

- `normalized` and `ZoneRules.isFixedOffset` share one predicate. `isFixedOffset` used to answer true for `CET` and `NZ` and false for `Etc/GMT+5`.

## [0.0.17] - 2026-11-17

### Fixed

- `ZonedDateTime/parse` follows `ISO_ZONED_DATE_TIME`: the offset is required, an optional `[zone]` follows it, the zone has to exist, and anything else throws `DateTimeParseException` (#33). A missing offset used to be read as UTC.
- `OffsetDateTime/parse` follows `ISO_OFFSET_DATE_TIME`, rejects a colon-less offset such as `+1100`, and throws `DateTimeParseException` on bad input (#31). Seconds in an offset were double-counted before.
- `ZoneId/of` throws `ZoneRulesException` for an unknown region, where it used to return a zone with UTC rules (#32).
- Region ids without a slash (`CET`, `NZ`, `Japan`, `EST5EDT`) and prefixed offsets (`UTC+01:00`, `GMT-5`) no longer resolve to offset 0. Backward-linked zones are looked up under their canonical name.

## [0.0.16] - 2026-11-13

### Changed

- Requires jolt v0.8.24 or newer.

### Fixed

- Requiring `jolt.time.fmt` no longer makes `jolt build --tree-shake` skip for every app that uses it (#28).

## [0.0.15] - 2026-11-09

### Added

- `Locale` display names: `getDisplayName`, `getDisplayLanguage`, `getDisplayCountry`, `getDisplayScript` and `getDisplayVariant`, in the default display locale or a given one.
- `Locale/PRC` and `Locale/TAIWAN`.

### Changed

- Display names cover every language, region and variant the JDK has a locale for and every script it can name, with Traditional Chinese tables (zh-TW, zh-HK and zh-MO).
- The README says what the bundled locale data covers and that Unicode locale extensions are not modelled.

## [0.0.14] - 2026-11-09

### Added

- `OffsetTime` answers `get`, `getLong` and `isSupported`.

## [0.0.13] - 2026-11-04

### Added

- `TextStyle`, and localized display names for `Month`, `DayOfWeek` and `ChronoField` (including narrow and standalone forms).
- `Locale` models script and variant, with `getScript`, `getVariant` and `Locale/of`. Number symbols and currency data cover more countries.
- `FormatStyle` is declared as an enum.

### Changed

- A `Locale` prints as `en_US`, as the JDK's `toString` does.
- `ZoneId/systemDefault` follows `TimeZone/getDefault`.

### Fixed

- `DateTimeFormatter` `withZone` is honored. The ISO formatters print and parse optional offset and zone sections, and `ZonedDateTime/parse` with `ISO_ZONED_DATE_TIME` keeps the parsed offset and region.
- `RFC_1123` prints `GMT` and a one-digit day, and `z` prints the short zone name.
- `appendFraction` reads a field's constant name through `.name`.

## [0.0.12] - 2026-10-17

### Fixed

- `compareTo` on `ZoneOffset`, `ZonedDateTime` and `OffsetDateTime` follows the JDK's ordering, and a value of another type throws `ClassCastException` (#21).

## [0.0.11] - 2026-10-06

### Changed

- The tick dependency excludes `cljs.java-time` (#19, #20).

## [0.0.10] - 2026-09-30

### Added

- `LocalDateTime/ofInstant`, and `LocalDateTime/ofEpochSecond` applies its offset (#18).

### Fixed

- The ISO formatters print the fraction of a second the way java.time does: only when non-zero, up to nine digits, and in groups of three for `ISO_INSTANT` (#17). `withLocale` keeps that behavior.

## [0.0.9] - 2026-09-07

### Added

- The machine's zone is registered as jolt core's default-zone provider, so a date formatted by core and one formatted through java.time name the same zone (#12).

### Changed

- Requires jolt v0.8.2 or newer.
- `jolt.time.fmt` references `jolt.host/register-extension!` directly, so `jolt build --tree-shake` can follow it (#14).

### Fixed

- `ZoneOffset/of`, `ofTotalSeconds`, `ofHours`, `ofHoursMinutes` and `ofHoursMinutesSeconds` validate component ranges and signs as the JVM does, and `+01:99` no longer parses as `+02:39` (#13).

## [0.0.8] - 2026-09-01

### Added

- The library declares the java.time classes it provides in `:jolt/provides` (#11).

## [0.0.7] - 2026-08-24

### Fixed

- `ZoneId/systemDefault` and `Clock/systemDefaultZone` answer the machine's zone, read from `TZ`, `/etc/localtime` and `/etc/timezone`, where both were fixed to UTC.
- `LocalDate/now`, `LocalTime/now`, `LocalDateTime/now` and `OffsetDateTime/now` apply the zone or clock they are given, and `ZonedDateTime/now` defaults to the machine's zone. `(t/today)` used to answer the UTC date.

## [0.0.6] - 2026-08-23

### Added

- `(.parse fmt s TemporalQuery)`, which parses strictly.
- `OffsetTime` parse and `compareTo`, and `X/from` across the temporal types.

### Fixed

- `ZoneOffset/of` and `ZoneId/of` accept only the JVM's id forms and throw `DateTimeException` otherwise.
- `getAvailableZoneIds` answers the 604-id IANA set instead of 29 legacy ids.

## [0.0.5] - 2026-08-14

### Added

- `DateTimeFormatterBuilder` gains `appendFraction`, `appendOffset` and `parseDefaulting`, and `appendFraction` accepts `MICRO_OF_SECOND`.
- An EPL-2.0 license.

### Fixed

- The parse walker no longer consumes a fraction twice when the pattern spells it out with an `S` run.

## [0.0.4] - 2026-08-01

### Added

- Number symbols and currency data for 25 locale ids, registered with jolt core.
- Month and day names registered as core's `:date-names` provider, so `SimpleDateFormat` renders them in an explicit locale.

### Fixed

- `ofLocalizedDate`, `ofLocalizedTime` and `ofLocalizedDateTime` resolve patterns and names per locale instead of using one US-shaped table. The `y` pattern letter means the full year.
- ROOT's month and day names are abbreviated as CLDR renders them.

## [0.0.3] - 2026-07-30

### Fixed

- Declared two forward-referenced vars, which jolt now reports at compile time (#3).

## [0.0.2] - 2026-07-26

### Added

- `Locale/getDefault`, `Locale/setDefault` and the fuller set of locale constants.

### Changed

- The library keeps only the zone and locale layer. The portable base java.time (util, impl, enums, local, amount, temporal, year, instant) now comes from jolt core.
- The `deps.edn` test task and the README run `jolt`, not `joltc`.

## [0.0.1] - 2026-07-14

First release of the jolt-lang/time library: the `java.time.*` surface as portable Clojure over jolt's value-semantics seams, with [juxt/tick](https://github.com/juxt/tick) on top.

Requires jolt v0.3.0+ (for the `__register-class-*` seams and Maven dep resolution). tick's full suite passes, along with the java.time conformance rows migrated from jolt's core corpus — 1020 assertions, verified in CI against the v0.3.0 release binary.

```clojure
{:deps {io.github.jolt-lang/time {:git/tag "v0.0.1" :git/sha "26ae332"}}}
```
