# 79. Time zones

- **Status:** Accepted
- **Date:** 2026-12-24
- **Amends:** [ADR 0020](0020-clock.md), sections 1 and 6 (the zone is no longer always UTC); [ADR 0049](0049-text-renderings.md), section 6 (the display form shows a moment in the reader's zone); [ADR 0078](0078-usb-sticks-in-media.md), section 4 (a stick's times are read in the system's zone)
- **Related:** #2127 (this decision), [ADR 0026](0026-commands-commit-their-own-versions.md) (commands commit their own versions), [ADR 0040](0040-package-state.md) (package state), [ADR 0042](0042-configuration-as-a-tree.md) (settings, section 7), [ADR 0050](0050-the-library-directory.md) (the library), [ADR 0053](0053-file-and-directory-times.md) (file times), [ADR 0061](0061-observing-files-and-directories.md) (observing files)
- **Amended by:** #2155, where the zones are one zip archive, `//library/time-zones.zip`, an ordinary file until the library can hold a file of the zip kind (#2162) (section 2); #2162, where the library can, and the archive is `//library/time-zones`, of the zip kind, so the paths of section 2 hold as written (section 2); #2156, where `UTC_Offset` gives an `Integer_32`, `Time.Zone` has `Abbreviation`, and every zone is given out through a public role, `Time.Zones_Service` (section 4); #2158, where petal reads the setting at each launch of a command with the role, instead of observing it (section 5); #2161, where the install asks for the zone without completion, `zone` doesn't say where the setting came from, and the system's zone is set through `zones`'s `Time.Zones_Admin`, granted as `Zones_Admin_Service` under `sudo time` (section 8)

## Context

Rose keeps no time zone. Every time is shown and read in UTC, which is right for nobody who lives somewhere else.

### What exists today

- **Times are UTC.** `Time.Clock.Realtime`, `Core.Units.Time` and file times (ADR 0053) count nanoseconds from 1970-01-01 UTC. The RTC holds UTC (ADR 0020, section 1).
- **ADR 0020 left the zone open.** It says that "a zone is a user setting, and belongs to whatever has settings", and asks how a zone is set and where it is kept.
- **`Ada.Calendar` asks one hook for the zone.** GNAT's `Ada.Calendar.Time_Zones` and the local-time parts of `Ada.Calendar` call `__gnat_localtime_tzoff` for the offset at a moment. The userland run-time system's hook, in `rts/user/support/rose-time.c`, always answers 0.
- **The display form shows moments in UTC** (ADR 0049, section 6): `08:13` today, `11-29 08:13` earlier in the year.
- **FAT times are read as UTC** (ADR 0078, section 4). FAT stores the local time of whoever wrote the stick, with no zone, so a stick written elsewhere shows times off by that zone's offset.
- **Settings are per package** (ADR 0042, section 7): installed defaults in the library, overrides in `home/package-state/<package>/settings/`, one value to a file.
- **Persistent processes outside a session** have no user: `media`, the display server, the HTTP server.

## Decision

### 1. A zone is a named zone from the tz database

- **A zone is a name from the IANA tz database,** such as `Europe/Amsterdam` or `America/New_York`, with its rules: its offsets from UTC, its daylight-saving changes, and its history. `UTC` is a zone too, and is the default.
- **A fixed offset isn't a zone.** `+01:00` is wrong for half the year wherever daylight saving applies, and a name is what people know their zone by.
- **The rules are the tz database's own compiled files** (TZif, version 2 or later, built "slim" by `zic`), one file to a zone. They carry every change since 1970, so a file time from last summer is shown in last summer's offset, and a rule for the years after their last change, which every reader has to apply anyway.
- **Only times are converted.** `Core.Units.Time`, `Realtime` and every stored time stay UTC. A zone changes how a moment is shown or read, never what is kept.
- **No leap seconds,** as ADR 0020 says. The `right/` zones aren't shipped.

### 2. The data is in the library

- **The zone files are in `//library/time-zones`,** as the tz database lays them out: `//library/time-zones/Europe/Amsterdam`. Names are exact (ADR 0042, section 1), as the database's are.
- **`//library/time-zones/version`** holds the database's release, such as `2026c`.
- **The build makes the files** from the tz database's source, which the build fetches at a pinned release and checks against its published hash. Slim files for every zone are about 450 KB. Aliases (`US/Eastern`, `GB`) are files of their own, not links, since the library has no links.
- **A release ships the database that was current when it was built.** Rules change a few times a year. An update replaces the library's copy (ADR 0031), and nothing else needs to change, since no process keeps a zone file open (section 4).

Amended by #2155. Each file is a process (ADR 0047), so a file for each zone would be about 600 processes, and would bring the install list near its limit. The zones are one zip archive instead, as the tz database lays them out, with `version` beside them: about 250 KB, deflated, made the same on every build.

- **The archive is `//library/time-zones`, a file of the zip kind** (amended, #2162), so the paths above hold as written: `list //library/time-zones/Europe` needs no view. The install list marks it `zip_archive`, and init creates it with `Create_File_Of_Kind`, having started the kinds before the install copies the first library file. `zones` still reads the archive's bytes with the zip library, through the `Files.File` that its entry gives. Until #2162 it was an ordinary file, `//library/time-zones.zip`, browsed through a view.
- **The build fetches the release from IANA** and checks it against its SHA-512, which the Makefile pins with the release. The pinned hash was taken from a release whose PGP signature by the tz maintainer checked.

### 3. A user's zone is a setting

- **The user's zone is a setting of `rose-core`:** the one-line file `//home/package-state/rose-core/settings/time-zone`, holding a zone's name, as ADR 0042, section 7 keeps settings. A user reads it with `cat` and changes it with `echo` or with `zone` (section 8). Its backup is the home directory's.
- **The system's zone is the installed default,** `//library/rose-core/settings/time-zone`. The installer writes it (section 8). It is the zone of a user who hasn't set one, and of processes with no user.
- **A name that isn't a zone is ignored,** with a message from whatever reads it, and the next layer is used: the system's zone, then `UTC`. A typo never stops a session.

### 4. A persistent `zones` process serves zones

```ada
interface Time.Zone is

   function Name return String;
   --  The zone's name, as the tz database spells it.

   function UTC_Offset (At_Time : Core.Units.Time) return Integer;
   --  Seconds to add to UTC for the local time at At_Time.

   function Offset_Until (At_Time : Core.Units.Time) return Core.Units.Time;
   --  When the offset at At_Time next changes, or the last Time if the
   --  zone has no change after it.

end Time.Zone;

interface Time.Zones is

   function Get_Zone (Name : String) return interface Time.Zone;
   --  The zone Name. Raises if there's no such zone.

   function System_Zone return interface Time.Zone;
   --  The system's zone (section 3).

end Time.Zones;

role Time.Zone_Service : Time.Zone;
```

- **`zones` is a persistent process of the base system,** launched by the install. It holds `//library/time-zones`, read-only, and reads a zone's file when a zone is first asked for. It keeps the zones it has read, so a zone costs one file read for as long as `zones` runs.
- **`Offset_Until` lets a client cache.** A client keeps an offset until the moment that `Offset_Until` gave, and asks again only after it, so converting a table of times costs a call or two, not one call per time.
- **`zones` reads only the library.** It doesn't read anyone's home directory. Which zone a session uses is the session's business (section 5), and `zones` only answers for a name.
- **A restore keeps `zones`'s state,** as any persistent process's. An update that changes the zone files replaces `zones` with the rest of the base system, and the new `zones` reads the new files.

Amended by #2156:

- **`UTC_Offset` gives an `Integer_32`.** The interface language has no `Integer`.
- **`Time.Zone` has `Abbreviation (At_Time)`,** such as `CET` or `CEST`, or the offset, such as `+0530`, where the database has none. `zone` shows it (section 8), and a table's heading or footer can (section 7).
- **`Time.Zones` is given out through a public role, `Time.Zones_Service`.** Petal needs it for the session's zone (section 5), and `zone` to check a name and to list the zones (section 8). It gives only what every user can read from the library.
- **A zone that a new version of `zones` can't find,** because the new database dropped it, is `UTC` from then on, since its holders' caps can't be taken back.
- **`System_Zone` never fails.** If the setting is missing or isn't a zone, it is `UTC`, and `UTC` is served even when the archive can't be read.

### 5. Petal gives the session's zone to its commands

Amended by #2158: petal reads the setting each time it launches a command with the `Time.Zone_Service` role, and keeps the zone while the setting names the same one, instead of observing the setting. Few commands have the role, a read is one lookup in home, and the result is the same: the next command gets the new zone, and a running one keeps its own. Petal gets `zones`'s `Time.Zones` from its own `Time.Zones_Service` role, which the supervisor passes on, and gives it to a command with that role.

- **Petal reads the user's setting when the session starts,** and observes it (ADR 0061), so a change applies to the commands that petal launches from then on.
- **Petal holds the session's zone,** from `Time.Zones.Get_Zone`, or the system's zone if the setting is missing or isn't a zone.
- **A command with the `Time.Zone_Service` role gets the session's zone.** Petal fills the role as it fills the clock role. Without the role, a command's zone is UTC, as every command's is today.
- **Running commands keep the zone they were given.** A command that runs while the user changes the zone goes on with the old one. A command is short, and a long-running one, such as a server, is told nothing of a session's setting anyway.
- **Processes outside a session get the system's zone** from `Time.Zones.System_Zone`, through the install's wiring, if they need a zone at all.

### 6. The run-time system asks the role

- **The generated main registers the role's zone with the run-time system,** as it registers the clock (ADR 0020, section 6, as amended by #1455).
- **`__gnat_localtime_tzoff` asks the registered zone** for `UTC_Offset`, and caches it until `Offset_Until`. With no zone registered, it answers 0, as now. So `Ada.Calendar.Time_Zones`, `Ada.Calendar.Formatting` and GNAT's local-time calls are local wherever a command has the role, with no change to programs that use them.
- **A zone's call that fails answers 0,** and the run-time system asks again at the next conversion. A time shown in UTC is better than a command that fails because the zone did.

### 7. Where times are local

- **The display form shows a moment in the reader's zone** (amends ADR 0049, section 6). Petal, whose adapter renders the table since #1969, reads the zone through the `Time.Zone_Service` role. The short forms stay as they are (`08:13`, `11-29 08:13`, `2025-11-29`), in local time, and a table whose zone isn't UTC says which zone it is in its footer or heading, once. The text and JSON forms stay UTC, since they are read by programs.
- **A time that a person types is local.** `since 2026-12-01` and every argument that parses a moment read it in the command's zone. A typed moment can end in `Z` or an offset (`+01:00`), as ISO 8601 allows, and is then read as given.
- **A time that falls in a gap or an overlap,** such as 02:30 on the night clocks go forward or back, is read as the earlier of the two offsets, as most systems do. A command that can tell says so.
- **FAT times are read in the system's zone** (amends ADR 0078, section 4). `media` has no user, and a stick is most likely written on a machine in the same place. A stick written elsewhere still shows its times off by the difference. Since #2160, the install saves `media`, and init launches it after `zones`, with the `Time.Zones_Service` role: `zones` isn't running yet when the install launches its programs. `media` asks `System_Zone` each time a stick comes, so a change to the system's zone holds from the next stick.
- **Logs and the serial console stay UTC.** They are read by programs, and they must agree across a restore and across users.

### 8. Setting the zone

- **The installer asks for the zone,** after the first user's name and password, with `UTC` as the default answer (amended, #2161: init asks, on the console, without completion, and asks again for a name that isn't a zone). A machine installed without a question, as the tests' are, gets `UTC`. The answer is the system's zone (section 3).
- **`zone` with no argument** shows the session's zone, its current offset and abbreviation (amended, #2161: not where the setting came from, which a command can't tell, since its package state shows the library's setting through it; `zone --system` shows the system's zone).
- **`zone NAME`** checks that NAME is a zone, writes the user's setting, and commits it (ADR 0026). Petal sees the change (section 5).
- **`zone --system NAME`** sets the system's zone. It writes the library's settings, so it needs elevation (`sudo`) (amended, #2161: `zones` serves `Time.Zones_Admin`, whose `Set_System_Zone` writes the setting through a writable cap that init gives it to the library's `rose-core/settings`, and nothing else. Init uses it to set the installer's answer, and gives it to the rights broker, which grants it as `Zones_Admin_Service`, in the category `time`. `zone` takes the role as optional, so `sudo time zone --system NAME` sets the zone, and `zone` without `sudo` does everything else).
- **`zone --list [AREA]`** lists the zones, as `list //library/time-zones/AREA` would (through the archive's view, until #2162, which made it a directory) (amended, #2161: `Time.Zones` gives them, with `Zone_Count` and `Zone_Name`, so that `zone` needs no library role).

## Consequences

- People see times in their own zone at the console, with daylight saving right, now and in the past.
- Stored times don't change, and neither does anything that programs read: the clock, file times, the text and JSON forms, logs.
- Programs that use `Ada.Calendar`'s local time need only the role, not new code.
- There is one more persistent process, `zones`, and one more interface package, `Time.Zone` with `Time.Zones`.
- The library grows by about 450 KB, and the build fetches the tz database at a pinned release.
- A rule change in some country needs a Rose update to show. Between updates, times in that zone are off by the change after it takes effect.
- A command launched before a zone change keeps the old zone until it ends.
- A FAT stick written in another zone still shows times off by the difference between the zones.

## Alternatives considered

- **Fixed offsets.** Simple, and wrong half the year wherever daylight saving applies.
- **Rules as POSIX TZ strings,** one line to a zone (`CET-1CEST,M3.5.0,M10.5.0/3`). Small, and right for the current rules, but a past time is shown with today's rules, which is wrong wherever a zone's rules changed.
- **The zone in the clock's role.** The clock is one for the whole system, and a zone belongs to a user. A clock that served each user's zone would need to know whose it is.
- **The zone as text at launch,** as a Unix `TZ` variable. No server, but the run-time system would have to read zone files itself, every command would need the library, and there's no environment to put it in (the environment page is going away).
- **The zone held by the user server,** as a property of the user. It would be one more operation on `Users.User` and not a file that a user can read and back up. Settings already have a home (ADR 0042, section 7).
- **The run-time system reading zone files.** Every command that shows a time would need `//library/time-zones` and a TZif reader, and each would read the file again. `zones` reads it once.

## Open questions

- **Updating the database between releases.** A package of the tz database alone (ADR 0077) would let a rule change reach users before the next release.
- **Long-running programs.** A server that shows times to a user, such as the display's clock, may want to hear of a change of zone. That would be a signal on `Time.Zone`, which can be added without changing the operations above.
- **Showing the zone in a table.** Settled by #2159: a footer, one line after the rows, `times in America/New_York`, so that the heading stays the field names and a table in UTC has no extra line.

## Follow-up work

- The tz database in the build, and `//library/time-zones` (section 2).
- `zones`, `Time.Zone` and `Time.Zones` (section 4).
- Petal's setting, observation and role (section 5).
- The run-time system's zone and `__gnat_localtime_tzoff` (section 6).
- the display form, typed moments, and `media`'s FAT times (section 7).
- The installer's question and the `zone` command (section 8).
