# omnidiff.el

Native Emacs semantic and content-aware diffing backed by upstream [`omnidiff`](https://github.com/ivankovic/omnidiff) (`--mode json`), bringing OmniDiff's signature **"Only What Changed"** experience natively to Emacs — across Git diffs, arbitrary files, live buffers, raster/SVG images, archives, PDFs, fonts, cursors, and message catalogs.

![Dual connects the moved find_route call on lines 9 and 20. Thin boxes mark destination as it moves from the second argument to the first.](docs/images/dual-semantic-viewer.png)

## Features

### Dual Semantic Source Viewer
Dual compares real source buffers. It keeps each buffer's major mode and syntax highlighting, and never inserts padding lines. Open it from Magit with `d D`, from Overview with `d`, or directly by comparing files or buffers.

- **Token marks without source backgrounds**: inserts have a solid underline, deletes add a strike, updates use dots, and moves use dashes. Thin boxes identify the focused token and its counterpart. Terminal emphasis depends on the terminal's capabilities.
- **Two navigation levels**: `n`/`p` step through change stops across both panes. `.`/`,` visit individual ranges in the current pane. `RET` jumps to the counterpart and back. `i` opens a read-only comparison without changing either source buffer.
- **Header-line minimap & accessible fringe bars**: clickable cached SVG (GUI) / Unicode block (TTY) change-distribution minimap (`M`) showing your cursor position, unified active/inactive pane headers with smart path truncation, and distinct left-fringe patterns per operation (`insert`/`delete`/`update`/`move`) in graphical frames (`omnidiff-dual-show-fringe`).
- **Live SVG link map (`L`)**: the center seam connects changes with clickable curves and brackets. Dashed arrows trace moves. A focused offscreen arrow shows its destination line. `V` toggles move arrows. The map is built only when available in a graphical dual layout.
- **Context folding with scope breadcrumbs (`z`)**: collapse unchanged line runs into clickable inline fold banners displaying `@ <enclosing declaration>` breadcrumbs; folds expand automatically on click, `RET`/`TAB`, change jumps, or `isearch`.
- **Live worktree editing (`e`) & change-stop revert (`r`/`u`)**: unlock editable AFTER files or live buffers into `omnidiff-dual-edit-mode` (without shadowing normal editing keys) and recompute semantic overlays asynchronously on save (`on-save`, default) or after typing pauses (`idle`), or atomically revert individual semantic change stops (`r`) and undo (`u`).
- **File review**: use `]` / `[` to navigate and `R` to mark files reviewed. `O` opens the file checklist. Narrow frames display one pane; `o` flips sides.

Press `i` on a moved argument, then `TAB` to align the surrounding code in a read-only preview. Here, `target` changed position and `limit` changed value. Neither source buffer needs padding lines.

![Inspect aligns lines 11 and 22 of the inbound function. It reports target moving from argument 2 to 1 and shows limit changing from 3 to 5.](docs/images/dual-inspect.png)

### Syntax-Highlighted Multi-File Overview
Powered by a parallelized `--mode json` worker pipeline (`omnidiff-max-parallel`), Overview buffers render multi-file Git diffs with native Emacs `font-lock` syntax highlighting:

- **Unified checklist**: shared context appears once, with token marks over native syntax. Open Dual for a side-by-side comparison.
- **Semantic summary badges, reviewed checklist (`R`) & trivial-file folding (`F`)**: file headers display semantic badges (`whitespace only`, `comment only`, `moved only`, `new file`, `deleted file`, `no changes`), renamed file indicators (`REN`), and synced reviewed checkmarks (`✓`); press `F` to fold/unfold trivial files, or let large diffs open as a scannable folded checklist (`omnidiff-overview-auto-fold-threshold`).
- **Cached handoff**: `d` on a text file or `RET` on its header reuses the diff when the source still matches the snapshot.
- **Structured navigation & verbosity controls**: collapsible file cards and hunk headers (`TAB`/`S-TAB`), hunk (`n`/`p`) and file (`]`/`[` or `N`/`P`) jumps, sticky file orientation in the header line, jump-to-source (`RET`), verbosity presets (`m`: `minimal` / `full` / `default`), and CLI semantic flags (`W` for `--whole-updates`, `I` for `--paint-reindent-moves`).

![Unified Overview shows two of five files reviewed. Comment-only and whitespace-only changes are folded, leaving the fare and station changes open.](docs/images/overview-unified.png)

### Visual Image Diffing
Inline raster image comparison (`PNG`, `JPEG`, `GIF`, `WebP`, `TIFF`, `BMP`, `ICO`, `HEIC`, etc.) plus collapsible visual previews above `.svg` XML diffs (with Git LFS smudging support):

- **Swipe (`2`)**: zero-redecode `(slice ...)` split curtain with region auto-aim, mouse click/drag, full `0%–100%` travel, and zero-offset dual-contrast divider.
- **Side-by-side (`1`)**: compare both images at once.
- **Spotlight & Pixel Diff (`3`, cycle style with `s`)**: side-by-side **Spotlight** (`spotlight-sbs`, default) desaturates unchanged context while keeping changed pixels crisp with a warm-amber tint and 1px outer contour; press `s` to cycle through single-pane Spotlight, classic ImageMagick pixel mask (with adjustable `-fuzz`), and built-in alpha-aware `librsvg` RGB+α delta preview (with adjustable gain).
- **Advanced comparisons**: run `M-x omnidiff-image-mode-onion` or `M-x omnidiff-image-mode-blink` on an image card. These modes are not part of the normal `i` cycle.
- **Inspection tools**: changed-region boxes and a crop loupe (`r`, `<`/`>`), transparent backdrop cycling (`t`), zoom (`+`/`-`/`0`), exact revision blob viewing (`RET`/`o`), external viewer (`x`), responsive window-resize reflow, compact pixel-identical cards, deferred loading (`L`/`C-u L`), and sub-character TTY delta cards.

**Side-by-side (`1`)** compares both versions of the Harbor Express map.

![The old route goes through East Quay in 24 minutes. The new route goes through Market in 18 minutes.](docs/images/image-diff-side-by-side.png)

**Swipe (`2`)** opens by default. Press `r` to see changed regions, then `<` or `>` to inspect one in the loupe.

![The swipe divider is at 40%. Dashed boxes mark changes on the map, and the loupe compares the 24 and 18 minute journey times.](docs/images/image-diff-swipe.png)

**Pixel Diff (`3`)** uses Spotlight to mute unchanged areas when ImageMagick is available.

![Spotlight keeps the old orange detour and the new green route in color while fading the unchanged stations.](docs/images/image-diff-spotlight.png)

### Container & Non-Text Content Diffing
Structured member-level diff cards rendered directly from `--mode json`:

- **Archives** (`ZIP`, `JAR`, `DOCX`, `EPUB`, `TAR`, `.gz`, `.bz2`, `.xz`/`.lzma`): lists changed, added, and removed members with text/picture/binary/nested-container summaries. Press `RET` on any member to extract it (via `python3`, bounded by `omnidiff-archive-extract-max-bytes`) and drill down recursively into the Dual viewer, Image viewer, or a nested Overview card.
- **Documents (PDF)**: page-by-page change summaries; press `RET` on a changed page to rasterize both revisions (via `pdftoppm` or `mutool`) and inspect them visually in the Image viewer.
- **Fonts, Cursors & Message Catalogs**: structured member summaries showing changed, added, removed, and unchanged counts.
- **Optional terminal viewer**: `M-x omnidiff-open-in-tui` opens the current file pair in the upstream interactive viewer. It loads separately and is not needed for normal Emacs TTY review.

![The PDF card lists changed pages and a new page. The ZIP card lists changes to stop data, the route map, and fare files.](docs/images/container-diff.png)

### Appearance

Dual and Overview share the same token marks. Configure `omnidiff-color-scheme` to choose `omni-semantic`, `calm-modus`, or `neutral-paper`. Theme changes update the palette automatically.

### Magit integration

Run `M-x omnidiff-magit-setup` once, then press `d D` (Semantic Diff) in Magit. Ordinary Magit commands and keys are unchanged.

![The Actions section of Magit's diff menu lists D Semantic Diff alongside the native diff commands.](docs/images/magit-semantic-diff.png)

| At point | Comparison |
|---|---|
| Unstaged file | Index → worktree |
| Staged file | HEAD → index |
| Untracked file | Empty file → worktree |
| Hunk or changed line | That file and line, on BEFORE for a deletion or AFTER for an addition |
| Selected files or a group heading | Unified Overview for the selection or group |
| Commit, revision range, or stash | The corresponding Git comparison |

For a text file, only the requested path is computed. `[` and `]` request neighboring files from the same Magit group. `O` opens the full filtered Overview; `q` returns directly to the originating view. Image and container cards open in Overview.

In read-only Dual, `s` stages a whole worktree file and `U` unstages a whole staged file after confirmation. These actions use Magit, not token-level patches. Unsaved changes must be saved before staging. For partial staging, use `C-c h` to return to the matching Git hunk and use Magit's own commands there. The handoff never changes the index. Lowercase `u` still means undo in Dual.

## Requirements

- Emacs 30.1 or later
- [`omnidiff`](https://github.com/ivankovic/omnidiff) CLI (`0.5.0+` for `--mode json`) in `exec-path`
- `git` in `exec-path` (required for Git/Magit commands; `omnidiff-files` and `omnidiff-buffers` work without Git)
- Optional:
  - `magit` for the optional `d D` Semantic Diff action
  - `modus-themes` — direct Modus palette token lookup (any light/dark theme works without it)
  - `eat` or `vterm` for `M-x omnidiff-open-in-tui`; built-in `ansi-term` is the fallback
  - `python3` — recursive `RET` archive member drilldown
  - `pdftoppm` (poppler) or `mutool` (MuPDF) — `RET` visual PDF page comparison
  - ImageMagick (`magick` or `compare`) — async pixel-mask diff in image `diff` mode (built-in `librsvg` SVG delta preview works without it)

## Installation

### `use-package` + `package-vc` (Emacs 30+)

```elisp
(use-package omnidiff
  :vc (:url "https://github.com/oatiz/omnidiff.el")
  :commands (omnidiff-diff omnidiff-show omnidiff-files omnidiff-buffers
             omnidiff-buffer-vs-head omnidiff-magit-setup)
  :init
  (with-eval-after-load 'magit-diff
    (omnidiff-magit-setup)))
```

Upgrading an existing config? Remove the old layout, highlight-style and bridge-style settings. Replace the three Magit menu bindings with `omnidiff-magit-setup`. Use `omnidiff-image-default-mode` for image cards. Restart Emacs after rebuilding to discard previously loaded keymaps and transient suffixes.

## Commands

| Command | Description |
|---|---|
| `omnidiff-diff` | Run `git diff` with `omnidiff` (Magit DWIM when in Magit; `C-u` prompts for a range; opens Dual directly on single text files when `omnidiff-single-file-entry` is `'auto`) |
| `omnidiff-show` | Show a revision (default HEAD) |
| `omnidiff-magit` | Review the active Magit selection, file or revision |
| `omnidiff-open-in-tui` | Open the current file pair in the optional terminal viewer |
| `omnidiff-files` | Compare any two files on disk (dispatches text to Dual with editable AFTER, images to the visual Image viewer, and containers/binaries to Overview) |
| `omnidiff-buffers` | Compare any two live Emacs buffers (including unsaved edits) in the Dual viewer |
| `omnidiff-buffer-vs-head` | Compare the current file buffer (including unsaved edits) against `HEAD` (or any revision with `C-u`), keeping the live buffer editable with `e` |
| `omnidiff-magit-setup` | Register the `D` action in the Magit diff transient |
| `omnidiff-apply-theme` | Re-apply semantic faces for the current Emacs theme (also runs automatically on theme enable/disable) |

## Keybindings in `omnidiff-dual-mode`

### Read-Only Semantic Review (`omnidiff-dual-mode`)

Press `?` to see the actions available for the current comparison. For an unstaged file opened from Magit, the menu includes `s` to stage the file and `C-c h` to review its Git hunk.

![Dual's command menu shows token navigation, display toggles, Stage file, and Review Magit hunk for an unstaged Python file.](docs/images/dark-theme-transient.png)

| Key | Command | Description |
|---|---|---|
| `n` / `p` | `omnidiff-dual-next-change` / `omnidiff-dual-prev-change` | Step to next/previous semantic change stop across both panes |
| `.` / `,` | `omnidiff-dual-next-token` / `omnidiff-dual-prev-token` | Visit the next/previous raw change range on this side |
| `i` | `omnidiff-dual-inspect` | Preview the token pair in a read-only bottom window |
| `RET` / `TAB` | `omnidiff-dual-jump-counterpart` | Expand fold banner at point, or jump to exact `move_target` / counterpart in opposite pane (press again to return) |
| `o` | `omnidiff-dual-switch-pane` | Switch focus to opposite pane (or flip displayed side in `single` layout) |
| `]` / `[` (`N` / `P`) | `omnidiff-dual-next-file` / `omnidiff-dual-prev-file` | Step to next/previous text file in a multi-file diff |
| `O` | `omnidiff-dual-open-overview` | Open the multi-file Overview on demand |
| `s` / `U` | `omnidiff-dual-stage-file` / `omnidiff-dual-unstage-file` | Confirm whole-file staging / unstaging via Magit |
| `C-c h` | `omnidiff-dual-review-hunk` | Return to the matching Git hunk in Magit without staging it |
| `z` | `omnidiff-dual-toggle-fold` | Toggle folding of unchanged line runs (with `@` scope breadcrumbs) |
| `m` | `omnidiff-dual-cycle-preset` | Cycle verbosity preset (`minimal` / `full` / `default`) and recompute |
| `W` | `omnidiff-dual-toggle-whole-updates` | Toggle `--whole-updates` and recompute |
| `I` | `omnidiff-dual-toggle-paint-reindent-moves` | Toggle `--paint-reindent-moves` and recompute |
| `S` | `omnidiff-dual-toggle-syntax` | Toggle native `font-lock-mode` syntax highlighting on both panes |
| `H` | `omnidiff-dual-toggle-counterpart-highlight` | Toggle counterpart cross-highlight in the opposite pane |
| `M` | `omnidiff-dual-toggle-minimap` | Toggle header-line SVG/TTY change minimap |
| `L` | `omnidiff-dual-toggle-link-map` | Toggle center SVG Bezier link map between dual panes (GUI) |
| `V` | `omnidiff-dual-toggle-link-map-moves` | Toggle move arrows in the bridge |
| `e` | `omnidiff-dual-toggle-edit` | Unlock editable AFTER buffer into live edit mode (`omnidiff-dual-edit-mode`) |
| `r` | `omnidiff-dual-revert-change` | Revert the semantic change stop at point into editable AFTER buffer (atomic undo, refuses `move` stops) |
| `u` | `omnidiff-dual-undo` | Undo the last revert/edit in editable AFTER buffer and refresh overlays |
| `R` | `omnidiff-dual-toggle-reviewed` | Mark/unmark current file as reviewed (syncs with Overview and jumps to next unreviewed file) |
| `g` | `omnidiff-dual-refresh` | Asynchronously recompute semantic diff and refresh overlays |
| `?` | `omnidiff-dual-help` | Open interactive `transient` menu with live toggle states |
| `q` | `omnidiff-dual-quit` | Close Dual session and restore windows/tab and buffers |

### Token comparison (`i`)

Use `n` / `p` in the preview to inspect tokens without moving the source cursor. `TAB` aligns a short excerpt, or isolates the unchanged argument inside an added or removed call. `s` temporarily skips an identical repeated substitution in the preview; press it again to restore the group. `RET` visits the selected token in the original pane. `q` closes without jumping.

Argument positions and wrappers use the major mode's syntax table on one line. A wrapper must reproduce the opposite line exactly when its two outer spans are removed. Matching scope context is labeled as inferred. Repeated text is not proof of a symbol rename. These hints use the installed diff, not another CLI run.

In the source pane, `r` still reverts a whole change stop, which can contain several tokens. The preview cannot revert edits. Refresh with `g` after editing if coordinates are stale.

### Live Editing (`omnidiff-dual-edit-mode`)

Active on the AFTER buffer after pressing `e`, leaving all normal editing keys untouched:

| Key | Command | Description |
|---|---|---|
| `M-n` / `M-p` | `omnidiff-dual-next-change` / `omnidiff-dual-prev-change` | Step to next/previous change stop while editing |
| `C-c RET` | `omnidiff-dual-jump-counterpart` | Expand fold banner at point or jump to counterpart |
| `C-c r` | `omnidiff-dual-revert-change` | Revert the semantic change stop at point into editable AFTER buffer |
| `C-c z` | `omnidiff-dual-toggle-fold` | Toggle folding of unchanged line runs while editing |
| `C-c ?` | `omnidiff-dual-help` | Open interactive `transient` menu |
| `C-c C-c` | `omnidiff-dual-toggle-edit` | Return to read-only review mode and refresh overlays |
| `C-c C-r` | `omnidiff-dual-refresh` | Manually recompute semantic diff overlays asynchronously |
| `C-c C-q` | `omnidiff-dual-quit` | Close Dual session cleanly |

## Keybindings in `omnidiff-mode` (Overview & Image)

### Overview & Container Navigation

| Key | Command | Description |
|---|---|---|
| `d` | `omnidiff-open-dual-at-point` | Open file at point in Dual Semantic Source Viewer |
| `n` / `p` | `omnidiff-next-hunk` / `omnidiff-prev-hunk` | Jump between hunks |
| `]` / `[` (`N` / `P`) | `omnidiff-next-file` / `omnidiff-prev-file` | Jump between file cards |
| `TAB` | `omnidiff-toggle-fold` | Fold/unfold current file card or hunk |
| `S-TAB` | `omnidiff-toggle-fold-all` | Fold/unfold all file cards |
| `R` | `omnidiff-toggle-reviewed` | Toggle reviewed status (`✓`), auto-fold card, and jump to next unreviewed file (invalidated automatically when OID/content changes on `g`) |
| `F` | `omnidiff-toggle-fold-trivial` | Fold/unfold trivial file cards (`whitespace-only`, `comment-only`, `refactor-moved-only`, `no-changes`) |
| `RET` | `omnidiff-jump-to-source` | Open source file at line, drill down into an Archive member or PDF page, or open exact compared image version |
| `m` | `omnidiff-cycle-preset` | Cycle verbosity preset (`minimal` / `full` / `default`) |
| `W` | `omnidiff-toggle-whole-updates` | Toggle `--whole-updates` and re-run |
| `I` | `omnidiff-toggle-paint-reindent-moves` | Toggle `--paint-reindent-moves` and re-run |
| `w` | `omnidiff-toggle-wrap` | Toggle line truncation |
| `g` | `omnidiff-refresh` | Re-run current diff in place (preserving image card states) |
| `?` | `omnidiff-help` | Open context-aware interactive `transient` menu (Overview or Image) |
| `q` | `quit-window` | Quit viewer |

### Image Diff Cards (`omnidiff-image-card-map`)

Active whenever point is inside an image card or `.svg` visual preview:

| Key | Command | Description |
|---|---|---|
| `1`–`3` / `i` | `omnidiff-image-mode-*` / `omnidiff-image-cycle-mode` | Select or cycle available comparisons: `1` side-by-side, `2` swipe, `3` pixel diff |
| `s` | `omnidiff-image-cycle-diff-style` | Cycle `3:diff` visual style (`spotlight-sbs` / `spotlight` / `mask` / `delta`) |
| `b` / `DEL` | `omnidiff-image-toggle-side` / `omnidiff-image-return-from-peek` | Flip `BEFORE` ↔ `AFTER` in place (`DEL` returns after peeking, otherwise scrolls down) |
| `h` / `l` (`←`/`→`, `,`/`.`, `=`) | `omnidiff-image-adjust-*` | Slide swipe curtain (or click/drag image), adjust onion opacity, or tune diff gain/fuzz (`S-←`/`S-→` or `C-u` fine step; `=` resets) |
| `+` / `-` / `0` | `omnidiff-image-zoom-*` | Zoom in/out (pixelated magnification for small icons) or reset to fit |
| `t` | `omnidiff-image-cycle-backdrop` | Cycle transparency backdrop (`auto` / `checker` / `light` / `dark` / `none`) |
| `r` / `<` / `>` | `omnidiff-image-toggle-regions` / `omnidiff-image-prev-region` / `omnidiff-image-next-region` | Toggle changed-region boxes and the crop loupe, or step between listed regions |
| `o` / `x` | `omnidiff-image-open-side` / `omnidiff-image-open-external` | Open exact BEFORE/AFTER image version in `image-mode` / open in system viewer |
| `L` (`C-u L`) | `omnidiff-image-force-load` | Force-load deferred or oversized image preview (`C-u L` loads all deferred cards) |

## Customization

All options belong to `M-x customize-group RET omnidiff RET`.

### General, Engine & Parallelism

| Option | Default | Description |
|---|---|---|
| `omnidiff-executable` | `"omnidiff"` | Executable name or path for the `omnidiff` CLI |
| `omnidiff-single-file-entry` | `'auto` | For standalone Git commands, open a single text file in Dual or set `'overview` to always show the checklist |
| `omnidiff-default-preset` | `'minimal` | Default verbosity preset: `'minimal`, `'full`, or `'default` (CLI saved setting) |
| `omnidiff-whole-updates` | `nil` | Pass `--whole-updates` to `omnidiff` |
| `omnidiff-paint-reindent-moves` | `nil` | Pass `--paint-reindent-moves` to `omnidiff` |
| `omnidiff-tui-launcher` | `'auto` | Terminal backend for `M-x omnidiff-open-in-tui`: `'auto` (`eat` → `vterm` → `ansi-term`), `'eat`, `'vterm`, `'ansi-term`, or `(fn argv buffer-name dir)` |
| `omnidiff-max-parallel` | `(min 12 (max 4 (num-processors)))` | Max concurrent `omnidiff` worker processes for Git diffs (`1` falls back to serial `GIT_EXTERNAL_DIFF`) |
| `omnidiff-max-parallel-blob-bytes` | `(* 32 1024 1024)` | Max blob bytes buffered per `git cat-file --batch` batch (multi-file diffs stream across batches; single oversized blobs fall back to serial `GIT_EXTERNAL_DIFF`) |
| `omnidiff-archive-extract-max-bytes` | `(* 64 1024 1024)` | Max uncompressed bytes (64 MiB) extracted for one archive member drilldown (`0` disables the limit) |
| `omnidiff-alignment-max-lines` | `8000` | Line threshold above which Patience/LCS alignment falls back to fast prefix/suffix anchors + interpolation |
| `omnidiff-line-spacing` | `0.15` | Buffer-local `line-spacing` in `omnidiff-mode` (`nil` for Emacs default) |
| `omnidiff-after-diff-hook` | `nil` | Normal hook run in the Overview buffer after rendering a diff |

### Dual Semantic Source Viewer

| Option | Default | Description |
|---|---|---|
| `omnidiff-dual-layout` | `'auto` | Initial pane layout: `'auto` (side-by-side when frame width ≥ `omnidiff-dual-min-width`), `'dual`, or `'single` |
| `omnidiff-dual-min-width` | `100` | Minimum frame width in columns for `'auto` layout to show dual panes |
| `omnidiff-dual-window-setup` | `'current-frame` | Window arrangement: `'current-frame` (restores winconf on quit), `'new-tab` (`tab-bar`), or `(fn before-buf after-buf session)` |
| `omnidiff-dual-show-minimap` | `t` | Show header-line SVG/TTY change-distribution minimap |
| `omnidiff-dual-show-fringe` | `t` | Show slim left-fringe change bars on changed lines in GUI frames |
| `omnidiff-dual-show-link-map` | `t` | Show live SVG Bezier link map connecting dual panes in GUI frames |
| `omnidiff-dual-link-map-width` | `52` | Target pixel width of the center link-map bridge window |
| `omnidiff-dual-link-map-line-numbers` | `'outer` | Line-number & fringe placement when link map is active: `'outer` (seamless center), `'inner`, or `'none` |
| `omnidiff-dual-link-map-show-moves` | `t` | Draw translucent Bezier ribbons for semantic `move` blocks in the link map |
| `omnidiff-dual-fold-unchanged` | `nil` | Initial unchanged-run folding: `nil` (unfolded), `'auto` (above `omnidiff-dual-auto-fold-lines`), or `t` (always) |
| `omnidiff-dual-context-lines` | `5` | Unchanged context lines kept visible around each change when folded |
| `omnidiff-dual-auto-fold-lines` | `600` | Line count threshold for `'auto` unchanged-run folding |
| `omnidiff-dual-sync-scroll` | `t` | Keep counterpart line aligned in the opposite pane while navigating |
| `omnidiff-dual-highlight-counterpart` | `t` | Cross-highlight the counterpart range in the opposite pane |
| `omnidiff-dual-live-update` | `'on-save` | Overlay recompute policy during live edit: `nil` (manual `C-c C-r`), `'on-save`, or `'idle` |
| `omnidiff-dual-live-delay` | `0.35` | Idle delay in seconds before recomputing overlays in `'idle` mode |
| `omnidiff-dual-syntax-max-bytes` | `(* 512 1024)` | Max ephemeral buffer size in bytes for automatic syntax highlighting |
| `omnidiff-dual-after-diff-hook` | `nil` | Normal hook run after a Dual session finishes applying a diff |

### Multi-File Overview

| Option | Default | Description |
|---|---|---|
| `omnidiff-overview-syntax-highlight` | `t` | Apply native Emacs `font-lock` syntax highlighting in JSON-backed Overview buffers |
| `omnidiff-syntax-highlight-max-bytes` | `(* 512 1024)` | Max source byte size eligible for Overview `font-lock` highlighting |
| `omnidiff-overview-context-lines` | `3` | Unchanged context lines shown around changed rows in JSON-backed Overview |
| `omnidiff-overview-auto-fold-trivial` | `nil` | Auto-fold trivial file cards on render: `nil`, `'whitespace-and-comments`, or `t` (all trivial summaries) |
| `omnidiff-overview-auto-fold-threshold` | `6` | File-count threshold at or above which Overview cards start folded as a scannable checklist (`nil`/`0` disables) |
| `omnidiff-overview-tab-width` | `4` | Tab stop width when expanding literal tabs in Overview (`nil` uses buffer `tab-width`) |

### Theme & Appearance

| Option | Default | Description |
|---|---|---|
| `omnidiff-color-scheme` | `'omni-semantic` | Palette style: `'omni-semantic`, `'calm-modus`, or `'neutral-paper` |
| `omnidiff-custom-palette` | `nil` | Alist of `(KEY . "#rrggbb")` overrides (`insert-bg`, `delete-bg`, `update-bg`, `move-bg`, `overlay-fg`, `gutter-insert`, `gutter-delete`, `gutter-update`, `gutter-move`, `accent`, `border`) |
| `omnidiff-dual-overlay-foreground` | `'preserve-syntax` | Foreground inside semantic token highlights: `'preserve-syntax` or `'uniform` |
| `omnidiff-ui-font-height` | `nil` | Optional height for `omnidiff-ui` chrome face (`nil`, float scale e.g. `0.9`, or integer 1/10pt) |

### Visual Image Diffing

| Option | Default | Description |
|---|---|---|
| `omnidiff-image-enabled` | `t` | Render inline visual image diffs in graphical frames |
| `omnidiff-image-default-mode` | `'swipe` | Default comparison: `'swipe`, `'side-by-side` or `'diff` |
| `omnidiff-image-diff-style` | `'spotlight-sbs` | Visual style for `3:diff` mode: `'spotlight-sbs`, `'spotlight`, `'mask`, or `'delta` |
| `omnidiff-image-diff-gain` | `4.0` | Default amplification factor for built-in SVG difference output |
| `omnidiff-image-diff-fuzz` | `0` | Default percentage `-fuzz` tolerance passed to ImageMagick `compare` |
| `omnidiff-image-backdrop` | `'auto` | Default backdrop: `'auto`, `'checker`, `'light`, `'dark`, or `'none` |
| `omnidiff-image-preview-svg` | `t` | Render collapsible visual preview above `.svg` XML diffs |
| `omnidiff-image-max-bytes` | `(* 16 1024 1024)` | Max compressed bytes per side auto-loaded (larger images wait for `L`) |
| `omnidiff-image-auto-load-limit` | `12` | Max image cards auto-loaded inline per buffer (extra cards wait for `L`) |
| `omnidiff-image-max-height` | `0.65` | Max rendered image height as window height fraction (float) or pixels (integer) |
| `omnidiff-image-external-viewer` | `nil` | Custom viewer command string or argv list (`nil` uses system `open` / `xdg-open`) |

## Development

```bash
make compile   # strict byte-compile (warnings as errors)
make test      # byte-compile and run ERT test suite
make test-src  # run ERT test suite directly against .el sources
make test-magit  # integration suite with Magit installed via package.el
make clean     # remove .elc artifacts
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
