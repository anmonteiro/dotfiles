local M = {}
local layouts = require("layouts")
local menus = require("menus")

local function active_window()
  local view = assert(rex.session.view {})
  for index, window in ipairs(view.windows or {}) do
    if window.window_id == view.active_window_id then return window, index, view end
  end
end

function M.focused_layer()
  local window = active_window()
  if not window then return end
  for _, layer in ipairs(window.layers or {}) do
    local panes = layer.blocks or {}
    for index, pane in ipairs(panes) do
      if pane.block_id == window.focused_block_id then
        return layer, index, window
      end
    end
  end
end

local function goto_tab(session_id, window_id)
  assert(rex.session.focus_window { window_id = window_id })
  rex.client.queue("session.select", { session_id = session_id, window_id = window_id })
end

local function pane_items(window)
  local items, current = {}
  for _, layer in ipairs(window.layers or {}) do
    for _, pane in ipairs(layer.blocks or {}) do
      local item = {
        id = pane.block_id,
        title = (#items + 1) .. ": " .. (pane.label or "Pane"),
        detail = pane.block_id == menus.marked and "Marked" or nil,
      }
      if pane.block_id == window.focused_block_id then
        item.subtitle = "Current pane"
        current = item
      end
      items[#items + 1] = item
    end
  end
  return items, current
end

function M.setup()
  menus.setup()

  local function arrange(_, args)
    local layer, _, window = M.focused_layer()
    if not layer or #layer.blocks < 2 then return end
    layouts.apply(window, layer, args.layout)
  end

  rex.action {
    name = "tmux_next_layout",
    title = "Next Pane Layout",
    run = arrange,
  }
  rex.action {
    name = "tmux_select_layout",
    title = "Select Pane Layout",
    args = { layout = "string" },
    run = arrange,
  }

  rex.action {
    name = "tmux_last_pane",
    title = "Go to Last Pane in Tab",
    run = function(ctx)
      local window = active_window()
      if not window then return end
      assert(rex.call("focus_history.reverse", {
        session_id = ctx.session_id, window_id = window.window_id,
      }))
    end,
  }

  rex.action {
    name = "tmux_rotate_panes",
    title = "Rotate Panes",
    description = "Rotate panes while keeping focus at the same position.",
    args = { reverse = "boolean?" },
    run = function(_, args)
      local layer, index = M.focused_layer()
      if not layer or #layer.blocks < 2 then return end
      local panes = layer.blocks
      local pivot = args.reverse and #panes or 1
      -- Move an end pane through the others without changing split sizes.
      for offset = 1, #panes - 1 do
        local other = args.reverse and #panes - offset or offset + 1
        assert(rex.session.swap_blocks {
          block_id = panes[pivot].block_id,
          other_block_id = panes[other].block_id,
        })
      end
      local step = args.reverse and -1 or 1
      assert(rex.session.focus_block {
        block_id = panes[(index - 1 + step) % #panes + 1].block_id,
      })
    end,
  }

  rex.action {
    name = "tmux_swap_pane",
    title = "Swap Pane with Neighbour",
    args = { direction = "string" },
    run = function(_, args)
      assert(args.direction == "previous" or args.direction == "next",
        "direction must be previous or next")
      local layer, index, window = M.focused_layer()
      if not layer or #layer.blocks < 2 then return end
      local panes = layer.blocks
      if window.zoomed_block_id then
        assert(rex.session.zoom_block { window_id = window.window_id, zoom = false })
      end
      local step = args.direction == "previous" and -1 or 1
      -- Unlike rotation, swap-pane keeps focus on the pane being moved.
      assert(rex.session.swap_blocks {
        block_id = panes[index].block_id,
        other_block_id = panes[(index - 1 + step) % #panes + 1].block_id,
      })
    end,
  }

  rex.action {
    name = "tmux_choose_pane",
    title = "Choose Pane in Tab",
    run = function()
      local window = active_window()
      if not window then return end
      local items = pane_items(window)
      if #items == 0 then return end
      local selected = rex.ui.pick { title = "Choose Pane", items = items }
      if selected then
        assert(rex.session.focus_block { block_id = selected })
      end
    end,
  }

  rex.action {
    name = "tmux_choose_tab",
    title = "Choose Tab in Session",
    run = function(ctx)
      local view = assert(rex.session.view {})
      local items = {}
      for index, window in ipairs(view.windows or {}) do
        items[index] = {
          id = window.window_id,
          title = index .. ": " .. (window.label or "Tab"),
          subtitle = window.window_id == view.active_window_id and "Current tab" or nil,
        }
      end
      if #items == 0 then return end
      local selected = rex.ui.pick { title = "Choose Tab", items = items }
      if selected then goto_tab(ctx.session_id, selected) end
    end,
  }

  rex.action {
    name = "tmux_status",
    title = "Show Time and Pane Information",
    run = function()
      local window, index, view = active_window()
      if not window then return end
      local _, current = pane_items(window)
      if not current then return end
      current.subtitle = "Pane " .. current.title
      current.title = string.format("%s · %d: %s", view.label, index, window.label)
      rex.ui.pick { title = os.date("%H:%M:%S · %A, %d %B %Y"), items = { current } }
    end,
  }

  for _, operation in ipairs({ "goto", "move" }) do
    rex.action {
      name = "tmux_" .. operation .. "_tab",
      title = operation == "goto" and "Go to Tab Number" or "Move Tab to Position",
      args = { index = "number?" },
      run = function(ctx, args)
        local input = args.index
        if input == nil then
          input = rex.ui.input {
            title = operation == "goto" and "Go to Tab" or "Move Tab",
            placeholder = "Tab number (starting at 1)",
          }
        end
        if input == nil then return end
        local view = assert(rex.session.view {})
        local windows = view.windows or {}
        local index = tonumber(input)
        assert(index and index % 1 == 0 and index >= 1 and index <= #windows,
          "Enter a tab number between 1 and " .. #windows .. ".")
        if operation == "goto" then
          goto_tab(ctx.session_id, windows[index].window_id)
        else
          local current
          for position, window in ipairs(windows) do
            if window.window_id == view.active_window_id then current = position end
          end
          if not current or current == index then return end
          -- Removing the current tab shifts subsequent positions left by one.
          local before = windows[index + (current < index and 1 or 0)]
          assert(rex.session.move_window {
            window_id = view.active_window_id,
            before_window_id = before and before.window_id or nil,
          })
        end
      end,
    }
  end

  rex.action {
    name = "tmux_show_keys",
    title = "Show Configured Shortcuts",
    run = function()
      local keymap = assert(rex.call("client.keymap", { server_actions = "configured" }))
      local titles, items = {}, {}
      for _, action in ipairs(keymap.actions or {}) do
        titles[action.name] = action.title
      end
      for index, binding in ipairs(keymap.bindings or {}) do
        items[#items + 1] = {
          id = tostring(index),
          title = (binding.mode and binding.mode .. ": " or "") ..
            table.concat(binding.keys, " "),
          subtitle = (binding.args and binding.args.layout) or
            titles[binding.action] or binding.action:gsub("^client%.", "")
            :gsub("[._]", " "),
        }
      end
      table.sort(items, function(a, b) return a.title < b.title end)
      rex.ui.pick { title = "Configured Shortcuts", items = items }
    end,
  }

  rex.action {
    name = "tmux_copy_page_up",
    title = "Enter Copy Mode One Page Up",
    run = function()
      rex.client.queue("pane.copy_mode.enter")
      rex.client.queue("pane.copy_mode.move", { to = "page_up" })
    end,
  }

  rex.action {
    name = "tmux_copy_goto",
    title = "Go to Scrollback Line",
    args = { line = "integer?" },
    run = function(_, args)
      local line = args.line or rex.ui.input {
        title = "Go to Scrollback Line", placeholder = "Lines from the bottom (0 for latest)",
      }
      if line == nil then return end
      local count = tonumber(line)
      assert(count and count >= 0 and count % 1 == 0, "Enter a nonnegative line number.")
      rex.client.queue("pane.copy_mode.move", { to = "history_bottom" })
      if count > 0 then
        rex.client.queue("pane.copy_mode.move", { to = "scroll_up", count = count })
      end
    end,
  }
end

return M
