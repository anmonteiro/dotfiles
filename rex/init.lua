-- Match the active tmux configuration: Ctrl+A prefix and one-based tabs.
-- Reload with Rex's Reload Config action or `rex config reload`.
-- See README.md for the shortcut audit and remaining differences from tmux.

local prefix = "ctrl+a>"
local function bind(key, action, args)
  rex.bind(prefix .. key, action, args)
end

require("tmux").setup()
require("floating").setup()

-- Press Ctrl+A twice to send Ctrl+A to the terminal.
bind("ctrl+a", "pane.send_key", { key = "ctrl+a" })

-- Match tmux: Ctrl+Enter sends Enter instead of an extended key sequence.
rex.bind("ctrl+enter", "pane.send_key", { key = "enter" })

-- Windows in tmux are tabs in Rex.
rex.action {
  name = "tmux_last_tab",
  title = "Go to Last Tab in Session",
  description = "Toggle between the last two tabs, like tmux last-window.",
  run = function(ctx)
    local view = assert(rex.session.view {})
    local target = assert(rex.call("focus_history.reverse", {
      session_id = ctx.session_id,
      not_window_id = view.active_window_id,
    }))
    if target.reversed then
      rex.client.queue("session.select", {
        session_id = target.session_id, window_id = target.window_id,
      })
    end
  end,
}
bind("c", "client.tab.new")
bind("n", "client.tab.next")
bind("p", "client.tab.previous")
bind("l", "tmux_last_tab")
bind("'", "tmux_goto_tab")
bind(".", "tmux_move_tab")
bind("tab", "tmux_choose_tab")
bind("shift+tab", "session.switch")
bind("w", "pane.go_to")
bind(",", "client.tab.rename")
bind("shift+7", "client.tab.close") -- &
for index = 1, 9 do
  bind(tostring(index), "client.tab.goto", { index = index })
end
rex.bind("alt+n", "client.tab.next")
rex.bind("alt+p", "client.tab.previous")

-- Native copy mode uses vi motions, v/V/Ctrl+V selections, and /? search.
bind("[", "pane.copy_mode.enter")
bind("pageup", "tmux_copy_page_up")
bind("]", "pane.paste")
-- Match copy-selection in tmux: y copies without leaving copy mode.
rex.bind("copy/y", "pane.copy")
rex.bind("copy/space", "pane.copy_mode.select", { mode = "char" })
rex.bind("copy/ctrl+c", "pane.copy_mode.exit")
rex.bind("copy/ctrl+j", "pane.copy_mode.yank")
rex.bind("copy/shift+;", "tmux_copy_goto") -- :
rex.bind("copy/backspace", "pane.copy_mode.move", { to = "left" })
rex.bind("copy/ctrl+h", "pane.copy_mode.move", { to = "left" })
rex.bind("copy/shift+j", "pane.copy_mode.move", { to = "scroll_down" })
rex.bind("copy/shift+k", "pane.copy_mode.move", { to = "scroll_up" })
rex.bind("copy/ctrl+down", "pane.copy_mode.move", { to = "scroll_down" })
rex.bind("copy/ctrl+up", "pane.copy_mode.move", { to = "scroll_up" })
rex.bind("copy/ctrl+[", "pane.copy_mode.exit")
rex.bind("copy/alt+\\", "tmux_last_pane")

-- Splits: custom | and -, plus tmux's default % and ".
-- Rex spells shifted symbols using the unshifted key on a US keyboard.
bind("shift+\\", "pane.split", { direction = "right" }) -- |
bind("-", "pane.split", { direction = "down" })
bind("shift+5", "pane.split", { direction = "right" }) -- %
bind("shift+'", "pane.split", { direction = "down" }) -- "
bind("z", "pane.zoom")
bind("x", "pane.close")
bind("o", "pane.focus_next")
bind("ctrl+o", "tmux_rotate_panes")
bind("alt+o", "tmux_rotate_panes", { reverse = true })
bind(";", "tmux_last_pane")
bind("shift+[", "tmux_swap_pane", { direction = "previous" }) -- {
bind("shift+]", "tmux_swap_pane", { direction = "next" }) -- }
bind("q", "tmux_choose_pane")
bind("m", "tmux_mark_pane")
bind("shift+m", "tmux_mark_pane", { clear = true })
bind("shift+,", "tmux_menu", { target = "tab" }) -- <
bind("shift+.", "tmux_menu", { target = "pane" }) -- >
bind("i", "tmux_status")
bind("t", "tmux_status")
bind("shift+t", "pane.rename")
bind("shift+2", "pane.float") -- @
bind("shift+8", "pane.new_floating") -- *
bind("g", "client.mode.enter", { name = "move", once = true })
bind("shift+1", "pane.move_to_new_tab") -- !
bind("shift+e", "pane.balance")
bind("space", "tmux_next_layout")
for _, preset in ipairs(require("layouts").presets) do
  bind("alt+" .. preset.key, "tmux_select_layout", { layout = preset.name })
end

-- Preserve Vim's own Alt+H/J/K/L split navigation when Vim is focused.
local focus_pane = require("navigation").focus
local terminal = "com.superlogical.terminal"
local vim_names = {
  vi = true, vim = true, nvim = true, lvim = true, view = true,
  nview = true, gvim = true, gview = true, vimdiff = true,
  nvimdiff = true, gvimdiff = true, viewdiff = true,
}

local function vim_focused()
  local process = rex.block.call(terminal, "process", {})
  if not process or not process.foreground then
    return nil
  end
  local foreground = process.foreground
  for _, value in ipairs({ foreground.name or "", foreground.argv0 or "",
      foreground.path or "" }) do
    local name = value:match("([^/]+)$") or value
    if vim_names[name:lower()] then
      return true
    end
  end
  return false
end

rex.action {
  name = "tmux_focus_pane",
  title = "Focus Pane (Wrap at Edge)",
  args = { direction = "string" },
  repeats = true,
  run = focus_pane,
}

rex.action {
  name = "tmux_navigate",
  title = "Navigate Pane (Vim Aware)",
  args = { direction = "string", key = "string" },
  repeats = true,
  run = function(ctx, args)
    -- If process detection fails, preserve the terminal's key handling.
    if vim_focused() ~= false then
      rex.client.queue("pane.send_key", { key = args.key })
    elseif args.direction == "last" then
      local _, err = rex.invoke("tmux_last_pane")
      if err then error(err, 0) end
    else
      focus_pane(ctx, args)
    end
  end,
}
rex.bind("ctrl+\\", "tmux_navigate", { direction = "last", key = "ctrl+\\" })

for _, entry in ipairs({
  { "h", "left" }, { "j", "down" },
  { "k", "up" }, { "l", "right" },
}) do
  local key, direction = entry[1], entry[2]
  bind(direction, "tmux_focus_pane", { direction = direction })
  rex.bind("alt+" .. key, "tmux_navigate", {
    direction = direction, key = "alt+" .. key,
  })
  -- Copy mode navigates panes directly, even when the pane is running Vim.
  rex.bind("copy/alt+" .. key, "tmux_focus_pane", { direction = direction })

  -- Rex resizes by percentage, whereas tmux resizes by terminal cells.
  bind("shift+" .. key, "pane.resize", { direction = direction, amount = 5 })
  bind("alt+" .. key, "pane.resize", { direction = direction, amount = 1 })
  bind("alt+" .. direction, "pane.resize", { direction = direction, amount = 5 })
  bind("ctrl+" .. direction, "pane.resize", { direction = direction, amount = 1 })
end

-- Ctrl+L clears terminal history at the shell and remains native in Vim.
rex.action {
  name = "tmux_clear",
  title = "Clear Terminal (Vim Aware)",
  run = function(ctx, args)
    if vim_focused() == false then
      local result, err = rex.block.call(terminal, "clear", {})
      if err ~= nil then error(err, 0) end
    end
    rex.client.queue("pane.send_key", { key = "ctrl+l" })
  end,
}
rex.bind("ctrl+l", "tmux_clear")

-- Sessions and configuration.
require("codex").setup()
bind("f", "find_codex_session")
bind("s", "session.switch")
bind("ctrl+j", "session.switch")
-- Close the viewing window or hide the app, leaving server sessions running.
bind("d", "client.window.close")
bind("ctrl+z", "client.visibility.toggle")
bind("shift+9", "session.previous") -- (
bind("shift+0", "session.next") -- )
bind("shift+4", "session.rename") -- $
bind("shift+;", "client.palette.toggle") -- :
bind("shift+c", "client.settings")
bind("shift+/", "tmux_show_keys") -- ?
bind("/", "tmux_show_keys")
bind("r", "client.config.reload")
