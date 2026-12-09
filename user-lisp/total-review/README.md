# Total Review 0.5.2

Total Review is an Emacs package for tracking which lines of a
text file you have personally reviewed. It leaves source files untouched, uses
Emacs's diff integration to map unchanged lines across edits, and keeps review
information in a central directory (not in Git).

Total Review uses SQLite for storage. Each profile has one database
file containing its project and global review records.

## Installation

Put `total-review.el` in your `load-path`, then load it or configure it as a
local package. This version targets Emacs 29.1 or later **with built-in SQLite
support** (`M-: (sqlite-available-p)` should return `t`). It also uses external
Git and a GNU-compatible `diff` command.

```elisp
(add-to-list 'load-path "~/.config/emacs/user-lisp/total-review/")
(require 'total-review)
(global-total-review-mode 1)
```

The global mode highlights files with saved review state, whether tracked or
not. It does not indiscriminately add every opened file to the database.
Enable `total-review-mode` manually to highlight any eligible file, even
before saving any review marks.

## Commands

| Command | Purpose |
|---|---|
| `total-review-track` | Start tracking the current file |
| `total-review-untrack` | Exclude the current file from project-wide review, preserving progress |
| `total-review-forget` | Select one or more saved files and erase review history, with confirmation; keep tracking status |
| `total-review-forget-dired` | Forget review history for marked Dired files, keeping tracking status |
| `total-review-forget-missing-files` | Forget review history for missing files in the current scope, keeping tracking status |
| `total-review-forget-project` | Delete all current project records in the active profile, including tracking, with confirmation |
| `total-review-track-project` | Add eligible project files, with confirmation |
| `total-review-track-dired` | Add marked Dired files |
| `total-review-untrack-dired` | Exclude marked Dired files, preserving progress |
| `total-review-list-skipped-project-files` | View project-filter exclusions and reasons |
| `total-review-mode` | Toggle pending-line highlighting in the current buffer |
| `global-total-review-mode` | Highlight files with saved review state in the active profile |
| `total-review-mark-reviewed` | Mark current/selected unchanged lines as reviewed |
| `total-review-mark-unreviewed` | Mark current/selected unchanged lines as unreviewed |
| `total-review-recover` | Recover reviewed lines from similar historical Git versions, with confirmation |
| `total-review-next` | Jump to next visible pending line in this file |
| `total-review-previous` | Jump to previous visible pending line in this file (wraps) |
| `total-review-random` | Jump to a random visible pending line in this file |
| `total-review-random-project` | Random pending line across eligible visible lines in the scope |
| `total-review-progress` | Show current file's baseline review percentage |
| `total-review-report` | Report progress in the project or global scope |
| `total-review-refresh` | Re-map lines against the baseline and refresh highlighting |
| `total-review-switch-profile` | Select a profile and refresh open buffers |
| `total-review-forget-profile` | Delete an entire selected profile database, with confirmation |

### Tracking, review history, and highlighting

Tracking only determines inclusion in project-wide reports and random review
navigation. `mark-reviewed`, `mark-unreviewed`, `progress`, `refresh`, `next`,
`previous`, and `random` work on an
eligible file regardless of tracking status. Marking an untracked file saves
review bits without tracking it; checking a previously unseen file's progress
or enabling its minor mode alone does not create a database record.

Untracking (including Dired) is reversible and does not require confirmation.
It preserves review history and does not turn off the minor mode. Tracking
again includes the existing marks in the report. Use `total-review-forget` to
reset all review history in the active profile, including historical Git
versions. A tracked file remains tracked with zero reviewed lines; an
untracked file's saved record is removed. Forget requires confirmation.

`M-x total-review-forget` offers standard minibuffer completion over saved
files in the current project (or the global scope outside projects), including
untracked files with review data and missing files. Select one or more files
using `completing-read-multiple` (normally comma-separated); Vertico and other
completion frontends work without a package dependency. One confirmation
covers the selection. Use `C-u M-x total-review-forget` to forget just the
current file without the selection prompt.

`total-review-forget-dired` uses marked local regular files (or the file at
point), ignores files without saved records, and confirms once. Each file's
own project or global scope in the active profile is used, just as with Dired tracking.
`total-review-forget-missing-files` selects missing saved paths in the current
project or global scope, including untracked records and paths whose parent
folders have been removed. It checks for absence under an accessible parent
and confirms once; it does not assume an inaccessible directory was deleted.
Both preserve tracking status.

`total-review-forget-project` is a complete reset, not a bulk per-file forget.
After confirmation, it deletes all rows for the current project in the
active profile, including tracking, saved history and snapshots. It disables
highlighting and cancels pending refreshes in affected open buffers. Source
files and unsaved edits are untouched, as are other projects, other profiles,
and the global database. It refuses to operate outside a project.


`total-review-mark-reviewed` and `total-review-mark-unreviewed` replace the
previous marking command names; update any personal key bindings accordingly.
Marking and unmarking a region **update all unchanged, reviewable lines**,
while silently skipping new or modified Git lines. A selection containing only
changed lines does nothing; it does not raise an error or write review state.
The same behavior applies when operating on just one line.
Both commands deactivate the region after successful completion, even if no
lines were eligible. If an error occurs, the region remains active.

## Git-backed review model

When a file exists as an ordinary file in the current Git `HEAD`, Total Review
reads the committed version from Git and uses it as the immutable baseline.
It stores one `0`/`1` bit per **committed line**:

- `1` — reviewed
- `0` — pending review

The live working buffer may have added, deleted, or modified lines. A unified
diff maps unchanged committed lines to their present positions. Working-buffer
lines that don't correspond to a committed line have an **unpersisted** third
state, `changed`, and cannot be marked. Deleted committed lines have no display
position but remain in the baseline and its review denominator.

**The Git index/staging area is ignored.** This package always compares the
committed `HEAD` version with the *current Emacs buffer*, even with unsaved
edits. It neither stages nor commits source files.

After a new commit is detected (including one made while Emacs was closed),
Total Review checks whether it has stored flags for that committed file
version. If so, it restores them. Otherwise it selects the closest known
ancestor commit as its transfer source, or the last used reviewed version
when no known ancestor exists, then transfers review bits across unchanged
lines using a diff. New or modified committed lines start pending.

Several committed versions of a file may have separate review states in the
same database. Switching back to a version already seen **restores its own
saved bits** rather than overwriting them with the last branch's review data.
Identical committed file contents share the same version within a tracked path,
even when reached through different commits.

Moved or copied text has no special treatment. Diff's ordinary unchanged-line
matching applies; moved blocks generally start pending again. Ambiguous or
repeated text may be matched differently by the diff algorithm.

Git uses immutable object IDs for committed contents. Those IDs are an internal
storage detail of Total Review; users interact with files and commits normally.
If Git eventually garbage-collects an old, unreferenced version, an attempted
transfer from that missing version will conservatively start with all lines
pending. A previously saved version of the *current* committed file can still
restore its stored bits.

**For a missing Git-backed path**, the database retains its review history.
This avoids losing progress when switching branches, deleting or renaming
files. Missing Git-backed paths are silently omitted from report totals and
random navigation, without warnings. If a path reappears, its retained review
state is used again. Select its stored path using `total-review-forget` to
explicitly reset its review history even while missing, or use
`total-review-forget-missing-files` for bulk cleanup. Its tracking status
is preserved; a missing tracked Git path retains only its last baseline with
zero review bits. There is no dedicated missing-path untrack command yet.

### Recovering review progress

After a Git amend, rebase, or branch switch, the normal inheritance algorithm
may not transfer all the marks from the version you were previously reviewing.
Use `M-x total-review-recover` in the affected file to recover additional
reviewed lines from historical versions saved for that file in the active
profile. Recovery compares committed contents, not the working buffer or Git
commit ancestry. It combines marks from all qualifying versions and never
removes existing marks. Historical review records and tracking status are
unchanged. Historical blobs that Git can no longer read are skipped.

A historical version qualifies when the number of unchanged lines divided by
the larger of the two committed line counts is at least 80%. Only unchanged
lines can contribute reviewed marks. Advanced users can change the percentage:

```elisp
(setq total-review-recover-similarity-threshold 90)
```

The accepted range is 0 to 100. Recovery asks for confirmation only when it
can add review marks; declining does not save the proposed recovery. It may
restore marks you intentionally removed in the past, which is why recovery
is explicit rather than part of automatic Git inheritance.

### What progress percentages mean

Percentages are based on **the full baseline**, not only lines currently
visible in the working tree. For example, if a 100-line committed file has 80
reviewed bits and 20 pending bits, its progress remains 80% even when you
remove or rewrite several lines without committing. The report separately
shows uncommitted changes as insertions and deletions, counting replacements
in both categories, not as a single changed line.

`total-review-next` and `total-review-previous` wrap around within the
current buffer. Navigation targets only pending committed lines that remain unchanged in the
working buffer. This means the number of navigable pending lines can be smaller
than the pending total shown in progress and reports.

The same progress wording is used in `mark-reviewed`, `mark-unreviewed`, `progress`, `refresh`
(when interactive), and the report summary:

```text
Reviewed 85 / 120 lines (70.8%), 35 pending
```

The report's Reviewed, Pending, and Total table columns are right-aligned.
The widths expand as needed for larger project-wide totals.

## Snapshot fallback

For a file outside Git or not yet committed in the repository's `HEAD`, Total
Review uses its original approach: it saves snapshot text and review bits together in a SQLite record, updating them when the buffer changes. Unsaved edits also participate
in this comparison. New or changed lines become unreviewed, and unchanged
lines inherit their bits. An empty file is still tracked.

When a snapshot-backed file first appears in a Git commit, the next review
operation transfers its existing bits to that committed baseline, switches its
backend to Git, and replaces the old snapshot and flags in one atomic SQLite
write. No explicit conversion command is needed.

Tracked snapshot-backed files confirmed missing are still automatically forgotten when
`total-review-report`, `total-review-random-project`, or
`total-review-track-project` scans their database, provided the parent directory
is accessible. Missing Git-backed files are *not* automatically forgotten.
Untracked records are excluded from these scans, so their saved history is
left alone.

## Appearance

Unreviewed, unchanged lines have a subtle underline. By default its color is
derived from the theme's `default` background (20% lighter for dark themes,
20% darker for light themes). It does not replace syntax highlighting or text
backgrounds, and theme changes recolor existing overlays. Changed working
lines have no Total Review overlay after synchronization.

During edits, existing overlays remain in place and follow the text. For
Git-backed files, a one-shot timer automatically recalculates the highlighting
after Emacs has been idle for 0.3 seconds. Multiple edits share a pending
refresh; saving, manually refreshing, or otherwise redrawing the highlighting
cancels the pending timer. Disabling the mode, changing major modes, or
killing the buffer also cancels it. The refresh is silent on success.

Overlays can be temporarily inaccurate between edits and a refresh. For
snapshot-backed files, automatic idle refreshing is deliberately disabled:
synchronizing a snapshot during editing could discard review marks for
transient changes. Those files retain the existing save-based and explicit
refresh behavior.

To override the generated face, define `total-review-pending-face` before
loading Total Review:

```elisp
(defface total-review-pending-face
  '((t (:underline "#fabd2f")))
  "Custom appearance of pending Total Review lines.")
```

## Database and profiles

`total-review-profile` is a plain string, defaulting to `"default"`.
Use `total-review-switch-profile` to change it interactively. The location of
all databases remains centralized.

`total-review-forget-profile` offers completion over existing profiles, including
`"default"` if its database exists. After confirmation, it deletes the selected
profile's SQLite file, including all project and global records. Other profiles
are left alone. If the active profile is deleted, it remains selected with no
saved data; open-buffer review highlighting is disabled and pending refresh
timers are cancelled. New review activity can recreate the profile.

The directory layout is:

```text
~/.config/emacs/total-review/
    default.sqlite
    first-pass.sqlite
```

Each profile has one table:

```sql
CREATE TABLE files (
    project TEXT NOT NULL,
    path TEXT NOT NULL,
    state TEXT NOT NULL,
    PRIMARY KEY (project, path)
);
```

The project key is the canonical absolute project root (with trailing slash),
or the empty string for files outside projects. The path is the canonical
absolute source filename. No filename or project-root hashing is required.
The state is a serialized Lisp plist: `:tracked` controls report inclusion,
Git records contain version-specific flags and commit/object IDs, and snapshot
records contain the source text and flags. SQLite writes the entire record
atomically. Connections are opened for each operation and closed afterward;
reading an absent profile never creates its database.

Use `M-x sqlite-mode-open-file` to inspect a profile database in Emacs.
Keep `total-review-directory` dedicated to Total Review. The database contains
review information and, for non-Git files, copies of source text; it is not
encrypted. Project deletion removes rows logically, not as a secure erase.

A single Git review record may grow as more committed versions are encountered;
there is currently no automatic pruning of historical review states.

## Project tracking filter

`total-review-track-project` uses `project-files` and respects exclusions from
the project's backend. It skips remote, symlink, non-regular, oversized
(above 1 MiB), or likely binary files (by extension or NUL bytes in the first
8 KiB). It also excludes Total Review's own central database directory.

When there are exclusions, the minibuffer reports **counts only**. Filenames
and reasons appear in `*Total Review Skipped*`, also available on demand using
`total-review-list-skipped-project-files`. Explicit tracking from a file or
Dired bypasses the binary/size filter.

## Limitations

- Files are identified by canonical absolute pathname; source renames are not
  automatically carried over.
- Multiple Emacs instances editing one database concurrently are unsupported.
  SQLite serializes writes, but Total Review performs read/modify/write operations
  that may overwrite concurrent changes. Close other sessions before deleting a profile.
- Git working-tree filters, alternative encodings, and line-ending conversion
  can create unexpected diff mappings. Test those workflows before depending
  on their review coverage.
- Git commands and GNU diff run as subprocesses. Reports over very large
  repositories may be slower than with the snapshot-only backend.

## Tests

From the extracted package directory:

```sh
emacs -Q --batch -L . -l total-review-tests.el -f ert-run-tests-batch-and-exit
```

Or within Emacs:

```elisp
(load-library "total-review-tests")
(ert-run-tests-interactively "^total-review-")
```
