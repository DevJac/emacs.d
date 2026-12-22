# Total Review 0.7.2

Mark the lines you have personally reviewed in a Git project. The underline shows where you still have work to do. The report gives you the project-wide view.

## Try it

Use Emacs 29.1 or later with SQLite support, Git and a command-line diff that accepts `-U0`. Check SQLite with `M-: (sqlite-available-p)`. Put the extracted directory on your load path. For example, if you extracted it under `user-emacs-directory/user-lisp/`, use

```elisp
(add-to-list 'load-path (locate-user-emacs-file "user-lisp/total-review-0.7.2"))
(require 'total-review)
;; Optional, automatically highlight files you have explicitly tracked.
(global-total-review-mode 1)
```

1. Visit a committed text file. Run `M-x total-review-track`. Git knows which version is committed. Total Review separately records whether you want to review that path in this profile.
2. Enable `M-x total-review-mode` if you skipped global mode.
3. Run `M-x total-review-mark-reviewed` on a line or a region. A region ending at the beginning of a line excludes that line. Use `total-review-mark-unreviewed` to reverse a mark.
4. Run `M-x total-review-next` to jump to the next pending line, or `M-x total-review-report` for clickable file names and project totals.

Tracking and highlighting are independent. Turning off highlighting preserves progress. Marking works with highlighting off. Trying to mark or manually enable the mode on an untracked path raises a user error. Global mode quietly skips it.

## What counts

The baseline is the file in HEAD. Both staged edits and unsaved changes can differ from it. A zero-context diff maps each unchanged buffer line back to its committed line. New or modified lines get no underline and marking skips them. A deleted committed line still counts toward progress until the deletion is committed.

For example, if you insert a line above two committed lines with flags `10`, the display uses `-10`. Marking the entire buffer saves `11`. The dash exists only while computing the display.

Blank lines count. Pending blank lines display an underlined space without changing your text. A final newline creates no extra line. A zero-line file is complete. The underline uses the 0.6.1 calculation. It lightens dark backgrounds by 20 percent or darkens light ones by 20 percent, falling back to a plain underline. Define a face named `total-review-pending-face` to override it.

Edits leave the existing overlays in place until 0.3 seconds of idle time. Saving and reverting refresh them immediately. Marking always compares the current buffer before updating SQLite. After an external checkout, revert the file if needed and use `total-review-refresh`. There is no background Git watcher.

## Versions and recovery

When you revisit a blob, its stored flags win, including explicit zeroes. For an unseen blob at a tracked path, Total Review checks the current commit's immediate parents in Git order. It transfers unchanged lines from the first parent with saved flags for that path. Everything else starts pending. It never searches grandparents automatically.

After an amend or rebase, try `M-x total-review-recover`. Recovery considers every other saved blob for that path in this profile that Git can still read. It offers to add reviewed marks from unchanged lines, preserving current marks. This can restore marks you deliberately cleared. Confirm only if that is what you want.

Similarity is the number of unchanged lines divided by the larger line count. The default minimum is 80 percent. Set `total-review-recover-similarity-threshold` or use `C-u M-x total-review-recover` for a one-time override. Automatic inheritance has no threshold.

## Commands

All names below have the `total-review-` prefix except `global-total-review-mode`.

| Commands | Purpose |
| --- | --- |
| `track`, `track-dired`, `track-project` | Add one file, a Dired selection or eligible files in the Git root. |
| `list-skipped-project-files` | Explain project exclusions without changing tracking. |
| `mode`, `global-total-review-mode`, `refresh` | Control or rebuild highlighting. |
| `mark-reviewed`, `mark-unreviewed` | Set or clear marks at point or across the region. |
| `next`, `previous`, `random` | Visit pending lines in this file. Next and previous wrap. |
| `random-project` | Choose uniformly among navigable pending lines across tracked files. |
| `progress`, `report` | Show committed totals for one file or the current repository. |
| `recover` | Propose additional reviewed lines from similar saved versions. |
| `switch-profile` | Select a separate review pass. A new name creates a database on first tracking. |
| `forget`, `forget-dired` | Clear all versions for selected paths. Keep present committed files tracked at zero. Use a prefix with `forget` for the current file. |
| `untrack`, `untrack-dired` | Remove tracking **and all saved versions** for the selected paths. |
| `forget-missing-files` | Remove tracking and history for missing paths. Beware of paths missing only on the current branch. |
| `forget-project`, `forget-profile` | Erase tracking and history for this root or delete the selected profile database file. |

Destructive commands ask for confirmation. Resetting a path without an available committed file removes its tracking. Switching branches on its own never purges missing paths.

Project tracking examines Git's index and nonignored untracked files. It skips paths without an ordinary file entry in HEAD, nonregular files on disk, database files, likely binaries and files larger than 1 MiB. See `total-review-binary-extensions` and `total-review-max-file-size`. Project operations run synchronously and may take time on large repositories.

## Storage and code tour

The default `total-review-directory` is now `total-review/` under your Emacs configuration directory. The 0.7 schema is unchanged. To continue using the previous location, put this before loading Total Review.

```elisp
(setq total-review-directory (locate-user-emacs-file "total-review-0.7/"))
```

Symbolic links to profile databases and their containing directories are allowed. Two profile names can therefore share a database. Forgetting a profile whose database file is a symbolic link removes the link, leaving its target database intact.

Total Review resolves the containing directory of a source file to its canonical path, keeping the filename unchanged. Git's committed file type determines whether the file is eligible for review. A committed symbolic link is excluded because its blob contains the link target path. If an ordinary committed file is temporarily replaced with a symbolic link in the working tree, Total Review compares the current buffer contents against the ordinary committed file, as with any other uncommitted change.

Each profile has its own SQLite file. There is no migration. The active profile defaults to `"default"`. Set `total-review-profile` in your init file to choose a different startup profile.

The table `trflags` has a composite primary key of `project_root`, `project_file` and `blob`. The fourth column, `flags`, contains one text digit per committed line. A row means the path is tracked, even when the flags string is empty. There is no serialized Lisp history, timestamp, or persistent buffer-local copy of the flags. A rename, different checkout root or different profile has a separate history.

To follow one mark through the source, start at `total-review--set-lines`. It calls `total-review--sync` to read a baseline and compute the working view. Look at `total-review--changed-hunks` and `total-review--line-map` for the coordinate conversion. Finally, `total-review--save-flags` persists the baseline and `total-review--draw` paints the working view. Avoid simultaneous edits to the same review from different Emacs processes. A later write can overwrite an earlier one.

## Tests

From the extracted directory, run

```sh
emacs -Q --batch -L . -l total-review-tests.el -f ert-run-tests-batch-and-exit
```

The tests use temporary Git repositories and profile directories, plus an in-memory SQLite database. They do not require your Git identity or your own review database.
