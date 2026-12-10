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

## tmux shortcut coverage

Audited on 2026-12-06 against the running tmux server's effective `prefix`,
`root`, and `copy-mode-vi` tables, including the overrides in
[`tmux.conf`](../nix/homies/tmux/tmux.conf). The custom keyboard bindings all have
Rex mappings. Of 102 effective prefix bindings, 71 are mapped and 31 remain
unassigned. Mouse bindings are excluded; the tmux config disables mouse support.

All keys below follow **Ctrl+A**, unless a row says otherwise. Uppercase letters
mean Shift. The Lua actions that fill gaps in Rex are in [`tmux.lua`](tmux.lua).

| Keys | Rex behavior |
| --- | --- |
| `c`, `n`, `p`, `l`, `1`–`9`, `,`, `&` | New, next, previous, last, numbered, rename, and close tab |
| `'`, `.` | Go to a tab number; reorder the current tab |
| `\|`, `-`, `%`, `"` | Split right / down |
| `o`, arrows, `;` | Next, directional, and last-pane focus |
| `Ctrl+O`, `Alt+O`, `{`, `}` | Forward/reverse rotation and previous/next pane swaps |
| `H/J/K/L`, `Alt+h/j/k/l`, `Alt+arrows`, `Ctrl+arrows` | Resize panes |
| `z`, `x`, `!`, `E` | Zoom, close, move pane to a new tab, balance splits |
| `@`, `*`, `T` | Float a pane, new floating pane, rename pane |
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
| Pickers | `w` opens Go to Anything; `q` shows a numbered picker instead of numbers overlaid on panes. `s` and `Ctrl+J` use Rex's session picker instead of tmux's tree mode. |
| Help / commands | `?` and `/` search this config's shortcuts, including copy-mode overrides. `:` opens the Rex action palette; `C` opens settings. Neither accepts tmux commands or options. |
| Pane names / floating panes | `T` sets a Rex pane label. `@` and `*` use Rex's floating-pane actions. |
| Clipboard | Copy and paste use the system clipboard instead of tmux's buffer stack; tmux copy-pipe commands are not run. |
| Copy selection | Rex's `v`, `V`, `Ctrl+V`, and Space toggle selection modes. Esc and Ctrl+[ exit copy mode; tmux clears the selection and stays in the mode. `y` copies without leaving copy mode. |

These **31 prefix bindings remain unported**:

| Keys | Missing behavior |
| --- | --- |
| `Space`, `Alt+1`–`Alt+7` | Cycle / select tmux's named layouts; Rex has no native preset-layout action |
| `#`, `=` | List / choose tmux paste buffers; Rex uses the system clipboard |
| `0` | Select tmux window index 0; Rex starts at 1 |
| `Tab`, `Shift+Tab` | This tmux build's floating window/session switch modes |
| `<`, `>` | tmux's window/pane context menus |
| `D`, `d`, `Ctrl+Z` | Choose, detach, or suspend a terminal tmux client |
| `m`, `M` | Mark / clear tmux's marked pane |
| `g` | tmux's floating-pane move key table |
| `i`, `t`, `~` | tmux status message, clock mode, message history |
| `Delete`, `Shift+arrows` | Refresh / pan a terminal client's viewport |
| `Alt+n`, `Alt+p` | Next / previous window with a tmux activity alert (unprefixed Alt+n/p still change tabs) |

Copy mode retains Rex's native vi motions, counts, searches, character jumps,
selection, and yank actions. The config adds tmux's `J/K`, `Ctrl+Up/Down`,
`Ctrl+H`, Backspace, `Ctrl+J`, `Ctrl+C`, Space, `y`, and Alt pane navigation.
The following tmux copy-mode features remain unported:

| Keys in copy mode | Missing behavior |
| --- | --- |
| `#`, `*`, `%` | Search for the cursor word; jump to the matching bracket |
| `:` | Go to a scrollback line number |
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
