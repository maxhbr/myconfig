# Fix khal listing for read-only calendars in maxhbr/myconfig

Implement and test a focused change in [myconfig](https://github.com/maxhbr/myconfig). Follow the repository's AGENTS.md and local conventions. Keep Home Manager responsible for generating khal's config.

## Reproduction and target

The affected user's `khal list` exits with `critical: default_calendar may not be read_only!`. All four calendar sections have `readonly = True`. The generated default section currently contains both `default_calendar=Calendar` and `highlight_event_days=true`.

Make listing work with all four calendars still read-only. Omit the default write destination entirely for this profile. Preserve event highlighting, colors, addresses, paths, locale and Europe/Berlin time zones. Keep `familie`, `google` and `knk` as single calendars and `tng` in discovery mode with its existing wildcard path.

## Trace the source before editing

Start with the following search from the repository root.

```sh
rg -n -g '*.nix' 'default_calendar|primaryCollection|highlight_event_days|primary\s*=|homeManagerOverwrites|\btng\b'
```

- `modules/myconfig.accounts/calendar-account.nix` defines the shared options for account-backed and standalone calendars.
- `modules/myconfig.calendar.nix` translates both forms into Home Manager accounts. Check the final merged values, including overrides and any host-specific imports.
- The [reviewed Home Manager revision](https://github.com/nix-community/home-manager/blob/e07373d2912055ee814b53067971ab098ac153d6/modules/programs/khal/default.nix#L238-L249) derives the default from the primary account's `primaryCollection` or account name. It also sets highlighting when a primary exists. Explicit `programs.khal.settings.default` values take precedence. Check the checkout's actual `flake.lock` input `home` if it differs.

`Calendar` may be a discovered collection under `tng`. The generated file alone cannot establish which Nix declaration selected it. Check both the primary flags and explicit khal settings. If the declaration lives in an unavailable private configuration, report the exact edit needed there and test a representative fixture.

## Implement the fix

1. Remove the affected calendar's `primary = true` if present. Remove an unused `primaryCollection` only after checking other consumers. Removing just the collection can cause fallback to the account name. Leave email primary settings alone.
2. Remove any explicit `programs.khal.settings.default.default_calendar` selecting the read-only destination for this profile. Avoid emitting an empty string or a literal null.
3. Preserve highlighting in the affected Home Manager profile if it was previously implicit.

   ```nix
   programs.khal.settings.default.highlight_event_days = true;
   ```

4. Add a focused regression test using the repository's existing test conventions. Clarify the option documentation if it implies that a default is required to list events.
5. Where the effective default is knowable at evaluation time, add a targeted assertion for a read-only khal destination. Use the final merged accounts and respect explicit writable overrides. Skip disabled khal configurations. Avoid guessing names from runtime discovery. If the current module cannot identify the destination reliably, keep the regression test and explain the limitation.

Keep vdirsyncer able to refresh the local copies. Preserve sync direction, scheduling, credentials, persistence and existing account inheritance. Avoid changing the lockfile, rewriting generated INI, adding a dummy calendar or redesigning the wrapper API.

## Verify and report

- Evaluate or build the affected configuration without activating it. Inspect the resulting Home Manager `xdg.configFile."khal/config".text`. Check the calendar sections and highlighting described above and confirm there is no `default_calendar` key.
- Cover a writable primary account as a control. Its default must still be generated. If adding validation, test both a rejected read-only default and a valid explicit writable override.
- With the generated config and local calendars available, run the following against the candidate file. Use isolated fixture directories if real calendars are unavailable. Include a discovered collection named `Calendar` in the fixture.

  ```sh
  khal -c "$candidate" printcalendars
  khal -c "$candidate" list >/dev/null
  ```

- Run the relevant repository checks and `git diff --check`. Report the actual source of the default, changed files, commands and results, and any unverified host-specific behavior. Omit private event details and credentials.
