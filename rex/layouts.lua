local M = {}

-- In next-layout order. The Alt+number shortcuts use a different order.
M.presets = {
  { key = 1, name = "even-horizontal", direction = "horizontal" },
  { key = 2, name = "even-vertical", direction = "vertical" },
  { key = 3, name = "main-horizontal", direction = "horizontal", main = "before" },
  { key = 6, name = "main-horizontal-mirrored", direction = "horizontal", main = "after" },
  { key = 4, name = "main-vertical", direction = "vertical", main = "before" },
  { key = 7, name = "main-vertical-mirrored", direction = "vertical", main = "after" },
  { key = 5, name = "tiled" },
}
local last = {}

local function lookup(name)
  for index, preset in ipairs(M.presets) do
    if preset.name == name then return index end
  end
  error("Unknown layout: " .. name, 0)
end

-- Split a pane we've already placed with one we haven't. Rex collapses the
-- old split on each move, so this builds any preset in n - 1 moves without
-- detaching blocks, starting new terminals or changing focus.
local function split(anchor, pane, direction, ratio, mirrored)
  assert(rex.session.move_block {
    anchor_block_id = anchor.block_id,
    block_id = pane.block_id,
    direction = direction,
    side = mirrored and "before" or "after",
    ratio = mirrored and 1 - ratio or ratio,
  })
end

local function even(panes, first, final, direction)
  for i = first, final - 1 do
    split(panes[i], panes[i + 1], direction, 1 / (final - i + 1))
  end
end

local function tiled(panes)
  -- tmux adds a row before adding a column. A short last row spans the width.
  local rows = math.ceil(math.sqrt(#panes))
  local columns = math.ceil(#panes / rows)
  for row = 1, rows do
    local first = 1 + (row - 1) * columns
    if row < rows then
      split(panes[first], panes[first + columns], "vertical", 1 / (rows - row + 1))
    end
    even(panes, first, math.min(first + columns - 1, #panes), "horizontal")
  end
end

function M.apply(window, layer, name)
  local previous = last[layer.layer_id]
  local current = previous and previous.index or 0
  local index = name and lookup(name) or current % #M.presets + 1
  local preset = M.presets[index]

  local panes = layer.blocks
  -- Rex returns panes in visual order. tmux still numbers the main pane
  -- first when it's at the bottom or right of a mirrored layout.
  if previous and previous.mirrored_main == panes[#panes].block_id then
    table.insert(panes, 1, table.remove(panes))
  end
  if window.zoomed_block_id then
    assert(rex.session.zoom_block { window_id = window.window_id, zoom = false })
  end

  local mirrored = preset.main == "after"
  if preset.name == "tiled" then
    tiled(panes)
  elseif preset.main then
    local across = preset.direction == "horizontal" and "vertical" or "horizontal"
    split(panes[1], panes[2], across, 0.6, mirrored)
    even(panes, 2, #panes, preset.direction)
  else
    even(panes, 1, #panes, preset.direction)
  end
  last[layer.layer_id] = { index = index, mirrored_main = mirrored and panes[1].block_id }
end

return M
