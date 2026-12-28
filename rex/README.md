# Rex

## Setup

From the root of this checkout, with Rex running:

```sh
ln -sfn "$PWD/rex" "$HOME/.config/rex"
rex config check
rex config reload
rex do client.theme.import path="$PWD/rex/themes/Taste.ghostty"
```

In Rex settings:

- **Themes > Dark Mode:** select **Taste** and turn **Use extended theme palette** off.
- **Terminal > Colors:** turn **Force theme palette for text**, **Improve text contrast**,
  and **Use Display P3 color space** off.
- **Terminal > Typography:** select **Fira Code**, **12 pt**.
- **Terminal > Cursor:** turn blinking off.
- **Interface:** select **Classic**, turn **Tint with theme** on, and turn
  inactive-pane fading off under **Active Pane**.

## Reload

After changing the config, run `rex config check`, then `rex config reload`
(or press **Ctrl+A**, then **r**).
After changing the theme, rerun the theme import command above.

## Copy mode and navigation

Press **Ctrl+A**, then **[** to enter copy mode. Use vi motions to move,
**v** to select, **Ctrl+V** for a rectangular selection, and **y** to copy.
**Enter** copies and exits; **q** or **Esc** exits.
Press **Ctrl+A**, then **]** to paste the clipboard.

- **Alt+H/J/K/L:** switch panes with wrapping, including in copy mode. Vim handles
  its own splits first, then hands navigation back to Rex at the edge.
- **Ctrl+A**, then **l**: toggle between the last two tabs in the current session.
- **Ctrl+A**, then **Ctrl+O**: rotate panes forward, keeping the split sizes and
  focus position, like tmux `rotate-window`. Floating layers rotate separately.
- **Ctrl+A**, then **Alt+O**: rotate panes in reverse.
- **Ctrl+A**, then **{** / **}**: swap the focused pane with the previous / next
  pane, wrapping at either end. Focus follows the moved pane.
- **Ctrl+A**, then **;**: toggle between the last two panes in the current tab.
  **Ctrl+\\** does the same outside Vim; **Alt+\\** does it in copy mode.
- **Ctrl+A**, then **q**: choose a pane in the current tab.
- **Ctrl+A**, then **w**: open Rex's Go to Anything picker.
- **Ctrl+A**, then **Tab** or **Shift+Tab** opens the tab or session picker.
- **Ctrl+A**, then **'** / **.**: go to a tab number / move the tab to a position.
- **Ctrl+A**, then **?** or **/**: search the configured shortcut list.

Pane navigation works around a Rex Server `0.1.0-preview.23` bug where moving
down from the bottom of three stacked panes wraps to the middle pane. It uses
native directional movement within the layout and selects the opposite edge
when wrapping.

Last-tab and last-pane switching use Rex's built-in `focus_history.reverse` API,
available in Rex Server `0.1.0-preview.23`. An older running server must be
restarted into a version providing this API; reloading the config alone does not
upgrade it.

## Pane layouts

Press **Ctrl+A**, then **Space** to cycle through the layouts in the order
below. Press **Ctrl+A**, then **Alt+1** through **Alt+7** to select one
directly. The next **Ctrl+A Space** continues from that preset.

| Shortcut after Ctrl+A | tmux layout | Arrangement |
| --- | --- | --- |
| `Alt+1` | `even-horizontal` | Equal columns |
| `Alt+2` | `even-vertical` | Equal rows |
| `Alt+3` | `main-horizontal` | First pane on top, others side by side below |
| `Alt+6` | `main-horizontal-mirrored` | First pane on the bottom |
| `Alt+4` | `main-vertical` | First pane on the left, others stacked on the right |
| `Alt+7` | `main-vertical-mirrored` | First pane on the right |
| `Alt+5` | `tiled` | Grid with a full-width last row |

Each tab and floating layer has its own cycle. The first step can look
unchanged if the panes already form equal columns. Changing layout unzooms
the focused pane and keeps focus on it. A single pane is left alone.
Rex uses a 60% main pane in place of tmux's fixed 24 rows or 80 columns.
Reloading the config resets the cycle.

Run `rex do ./rex/test-layouts.lua` from the checkout after reloading to
exercise the bindings in a temporary session.

## Pane marks and floating panes

Press **Ctrl+A m** to toggle a mark on the current pane. **Ctrl+A q** shows
the mark. Use **Ctrl+A >** to swap another pane with the marked one, or
**Ctrl+A <** to swap tabs within the same session. **Ctrl+A M** clears
the mark. Marks also clear when the config reloads.

With a floating pane focused, press **Ctrl+A g**, then one more key.

| Key | Action |
| --- | --- |
| `1`–`4`, arrows | Move to a corner or the middle of an edge |
| `Alt+1`–`Alt+4`, `Alt+arrows` | Fit a quarter or half of the tab |
| `0` | Fill the tab |
| `,`, `.` | Choose a position, or a position and size |
| `Esc` | Cancel |

## tmux shortcut coverage

Audited on 2026-12-20 against the running tmux server's effective `prefix`,
`root`, `move`, and `copy-mode-vi` tables, including the overrides in
[`tmux.conf`](../nix/homies/tmux/tmux.conf). The custom keyboard bindings all have
Rex mappings. Of 102 effective prefix bindings, 90 are mapped and 12 remain
unassigned. All 8 unprefixed keys and 19 move keys are mapped. The tmux
config disables mouse support, so the counts exclude mouse bindings.

All keys below follow **Ctrl+A**, unless a row says otherwise. Uppercase letters
mean Shift. See [`init.lua`](init.lua) for the bindings and [`tmux.lua`](tmux.lua),
[`layouts.lua`](layouts.lua), [`floating.lua`](floating.lua) and
[`menus.lua`](menus.lua) for the actions.

| Keys | Rex behavior |
| --- | --- |
| `c`, `n`, `p`, `l`, `1`–`9`, `,`, `&` | New, next, previous, last, numbered, rename, and close tab |
| `'`, `.` | Go to a tab number; reorder the current tab |
| `\|`, `-`, `%`, `"` | Split right / down |
| `o`, arrows, `;` | Next, directional, and last-pane focus |
| `Ctrl+O`, `Alt+O`, `{`, `}` | Forward/reverse rotation and previous/next pane swaps |
| `H/J/K/L`, `Alt+h/j/k/l`, `Alt+arrows`, `Ctrl+arrows` | Resize panes |
| `z`, `x`, `!`, `E` | Zoom, close, move pane to a new tab, balance splits |
| `Space`, `Alt+1`–`Alt+7` | Cycle or select a [pane layout](#pane-layouts) |
| `m`, `M`, `<`, `>` | Toggle or clear a pane mark, open the tab or pane menu |
| `@`, `*`, `T` | Float a pane, new floating pane, rename pane |
| `g` | Move or resize a floating layer |
| `Tab`, `Shift+Tab` | Choose a tab or session |
| `i`, `t` | Show the time and current session, tab and pane |
| `d`, `Ctrl+Z` | Close the Rex viewing window or hide the app |
| `[`, `PageUp`, `]` | Enter copy mode, enter one page up, paste clipboard |
| `s`, `Ctrl+J`, `(`, `)`, `$` | Session picker, previous/next session, rename session |
| `f`, `r`, `Ctrl+A` | Find Codex session, reload config, send Ctrl+A |
| `w`, `q`, `?`, `/`, `:`, `C` | Pickers, shortcut help, command palette, settings |
| Without prefix: `Alt+h/j/k/l`, `Ctrl+\` | Vim-aware directional / last-pane switching |
| Without prefix: `Alt+n/p`, `Ctrl+L` | Next/previous tab; clear history outside Vim |

Some mapped keys use Rex's UI or units rather than tmux's exact behavior:

| Area | Difference |
| --- | --- |
| Tabs | Rex numbers positions from 1 without gaps. tmux window indices can have gaps or include 0. `.` reorders tabs within the current session; it does not accept tmux target syntax. |
| Resize | Rex uses percentages instead of terminal cells. |
| Rotation / swaps | Operate within the focused Rex layer. |
| Menus and marks | The tab and pane menus offer a subset of tmux's commands. Marked swaps can cross layers and tabs in one session. |
| Time | `t` shows a snapshot with the same information as `i`. The time doesn't tick while the picker is open. |
| Client | `d` closes the Mac window and `Ctrl+Z` hides Rex. The server keeps running. |
| Pickers | `w` opens Go to Anything; `q` shows a numbered picker instead of numbers overlaid on panes. `s` and `Ctrl+J` use Rex's session picker instead of tmux's tree mode. |
| Help / commands | `?` and `/` search this config's shortcuts, including copy-mode overrides. `:` opens the Rex action palette; `C` opens settings. Neither accepts tmux commands or options. |
| Pane names / floating panes | `T` sets a Rex pane label. `@` and `*` use Rex's floating-pane actions. |
| Clipboard | Copy and paste use the system clipboard instead of tmux's buffer stack; tmux copy-pipe commands are not run. |
| Copy selection | Rex's `v`, `V`, `Ctrl+V`, and Space toggle selection modes. Esc and Ctrl+[ exit copy mode; tmux clears the selection and stays in the mode. `y` copies without leaving copy mode. |

The remaining **12 prefix bindings** are unassigned.

| Keys | Missing behavior |
| --- | --- |
| `#`, `=` | List / choose tmux paste buffers; Rex uses the system clipboard |
| `0` | Select tmux window index 0; Rex starts at 1 |
| `D` | Choose a tmux client |
| `~` | Show tmux message history |
| `Delete`, `Shift+arrows` | Refresh / pan a terminal client's viewport |
| `Alt+n`, `Alt+p` | Next / previous window with a tmux activity alert (unprefixed Alt+n/p still change tabs) |

Copy mode retains Rex's native vi motions, counts, searches, character jumps,
selection, and yank actions. The config adds tmux's `J/K`, `Ctrl+Up/Down`,
`Ctrl+H`, Backspace, `Ctrl+J`, `Ctrl+C`, Space, `y`, and Alt pane navigation.
In copy mode, `:` prompts for a scrollback offset measured from the bottom.
The following tmux copy-mode features remain unported:

| Keys in copy mode | Missing behavior |
| --- | --- |
| `#`, `*`, `%` | Search for the cursor word; jump to the matching bracket |
| `A` | Append selection to a tmux buffer and exit |
| `P`, `X`, `Alt+x` | Toggle position display; set / jump to a mark |
| `r`, `z` | Refresh tmux's copy view; center the cursor line |
| `Alt+e`, `Alt+o` | Open output in an editor; select command output |

## Find a Codex session

Press **Ctrl+A**, then **f**, paste the session UUID, and press **Enter**.
Or run:

```sh
rex do find_codex_session id=YOUR_SESSION_UUID
```
