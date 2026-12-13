# Celestial R: improvement plan

Written 2026-12-13 after reading the whole app and running probes on R 4.5.3 (all 42 listed packages installed).

## 1. Bugs found

Confirmed by running the code:

| # | Where | What happens |
|---|---|---|
| B1 | Cox, landmark, competing-risks, subgroup result text | `apply()` turns numbers into text, so the Cox narrative errors and subgroup text reports wrong significance |
| B2 | Descriptives result text | errors when skewness is selected (the default) |
| B3 | PH test result text | errors: `cox.zph` table is a matrix and has no `rho` |
| B4 | KM result text | pairwise comparisons never appear (wrong triangle of the matrix read) |
| B5 | KM survival-rate table | errors when there is no stratification |
| B6 | Competing risks | cumulative incidence at timepoints is always NA |
| B7 | Explore normality verdict | every "< 0.001" result is dropped from the vote |
| B8 | CSV import | blank cells are not counted as missing; column names are rewritten |
| B9 | Upload | Shiny's 5 MB default applies; the advertised 200 MB limit is never reached |
| B10 | Landmark | rows with missing time become all-NA rows and are counted as included |
| B11 | PSM | optimal, full and genetic matching need packages that are not listed or installed |
| B12 | Cox | VIF panel is empty; VIF and concordance CSV buttons have no handler |

Found by reading:

| # | Where | What happens |
|---|---|---|
| B13 | Import type change | wipes every recode, compute and bin done in Transform |
| B14 | Recode `else=` | turns missing values into the else category |
| B15 | Bin, custom or equal width | the lowest value becomes missing |
| B16 | Competing risks | missing event status is counted as censored |
| B17 | Dose-toxicity | missing toxicity grade is counted as no toxicity |
| B18 | Type change to Numeric | non-numeric text silently becomes NA |
| B19 | Compare means | interpretation p-value can differ from the table (Student vs Welch) |
| B20 | Abort buttons | shown in many modules, wired to nothing |
| B21 | Export "Run Batch" | fake: sleeps and reports success |
| B22 | ZIP export | needs an external `zip` program, usually absent on Windows |
| B23 | Frequencies | factor level order replaced by alphabetical order |
| B24 | PSM "Table 1" CSV | downloads raw rows, not Table 1 |
| B25 | Dark theme | several plots ignore the selected theme |

Statistical note: matched-cohort Cox models now cluster their standard errors on the matched set.

## 2. Speed and memory

- Startup: 9 s warm, 26 s cold, 53 entries attached, about 220 MB before any data. Attach only the core packages at launch and load the rest when an analysis is first opened.
- Data is inspected several times on each change, including hidden panels. Use one shared reactive and let hidden outputs sleep.
- Remove the unused `assets/` folder (2.7 MB).
- Linux: use binary packages from Posit Package Manager instead of compiling.

## 3. Packages on demand

Each analysis declares its packages. Opening one with missing packages shows a dialog (names, count), then a progress bar that advances once per package, dependencies included. Once installed they stay. No internet: clear message, app keeps running.

## 4. SPSS-style data editor

One data store holds the labelled data; import, editor and transform all write to it (this also fixes B13). Analyses get a converted copy (value labels as factors, user-missing as NA).

- Variable View: name, type, label, value labels, missing values, decimals, reorder, add, duplicate, delete.
- Data View: edit cells, add and delete rows, sort.
- Undo, and export to `.sav`, `.csv`, `.xlsx`.
- Limit: the `haven` library cannot write SPSS "measure level", so it is not offered.

## 5. UI and branding

Name "Celestial R", a small SVG logo, one colour system for light and dark, grouped sidebar, empty states that say what to do next. GitHub repository renamed to `CelestialR`.

## 6. Standalone or scripts

A true single-file app is not practical here: R plus these packages is about 1 GB per operating system, macOS builds need signing on a Mac, and on-demand installs need a writable R anyway. So: three scripts, each installing R if absent and then launching.

| OS | R source | Password prompt |
|---|---|---|
| Windows | CRAN installer, per-user, silent | none |
| macOS | CRAN `.pkg` | once |
| Linux | apt, dnf or pacman | once |

## Order of work

1. Bug fixes. 2. On-demand packages and startup. 3. Data editor. 4. UI and rebrand. 5. Install scripts.

Coding is delegated to Antigravity (`agy`); each phase is reviewed and run before the next.

## Status (2026-12-13)

Done: B1-B25 fixed or removed, on-demand packages, data editor, rebrand, install scripts, repo rename.

Not verified: an actual on-demand download; the install scripts on a machine without R; macOS and Linux at all.

Open: no single-file desktop app.
