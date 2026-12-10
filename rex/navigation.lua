local M = {}
local epsilon = 1e-9

local function active_window(view)
  for _, window in ipairs(view.windows or {}) do
    if window.window_id == view.active_window_id then return window end
  end
end

local function wrap_target(window, direction)
  local panes, focused = {}, nil
  local function collect(node)
    if not node then return end
    if node.block_id then
      panes[#panes + 1] = node
      if node.block_id == window.focused_block_id then focused = node end
    elseif node.split then
      collect(node.split.before)
      collect(node.split.after)
    end
  end
  -- Prefer the frontmost layer when two panes occupy the same position.
  for index = #(window.layers or {}), 1, -1 do
    local layer = window.layers[index]
    if layer.state ~= "minimized" then collect(layer.layout) end
  end
  if not focused then return end

  local axis = (direction == "left" or direction == "right") and 1 or 2
  local cross = 3 - axis
  local forward = direction == "right" or direction == "down"
  local rect = focused.rect
  local center = rect[cross] + rect[cross + 2] / 2
  local target, best_edge, best_distance
  for _, pane in ipairs(panes) do
    local candidate = pane.rect
    local overlap = math.min(rect[cross] + rect[cross + 2],
      candidate[cross] + candidate[cross + 2]) - math.max(rect[cross], candidate[cross])
    if pane ~= focused and overlap > epsilon then
      local edge = forward and candidate[axis] or -(candidate[axis] + candidate[axis + 2])
      local distance = math.abs(center - candidate[cross] - candidate[cross + 2] / 2)
      if not target or edge < best_edge - epsilon
          or (math.abs(edge - best_edge) <= epsilon and distance < best_distance - epsilon) then
        target, best_edge, best_distance = pane.block_id, edge, distance
      end
    end
  end
  return target
end

function M.focus(ctx, args)
  local view = assert(rex.session.view {})
  local window = active_window(view)
  if not window then return end
  local focused = window.focused_block_id

  -- Preview.23 wraps Down from the bottom pane to the middle of a three-pane
  -- column. Keep native movement within the layout, then wrap to its far edge.
  local result = assert(rex.session.focus_direction {
    direction = args.direction, wrap = false,
  })
  if result.revision ~= view.revision then
    local updated = active_window(assert(rex.session.view {}))
    if not updated or updated.window_id ~= window.window_id
        or updated.focused_block_id ~= focused then return end
    window = updated
  end

  local target = wrap_target(window, args.direction)
  if target then assert(rex.session.focus_block { block_id = target }) end
end

return M
