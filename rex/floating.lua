local M = {}
local tmux = require("tmux")

-- Each coordinate is a fraction of the space left around the floating layer.
local positions = {
  { key = "0", title = "Centre", x = .5, y = .5 },
  { key = "1", title = "Top Left", x = 0, y = 0 },
  { key = "2", title = "Top Right", x = 1, y = 0 },
  { key = "3", title = "Bottom Left", x = 0, y = 1 },
  { key = "4", title = "Bottom Right", x = 1, y = 1 },
  { key = "up", title = "Top", x = .5, y = 0 },
  { key = "down", title = "Bottom", x = .5, y = 1 },
  { key = "left", title = "Left", x = 0, y = .5 },
  { key = "right", title = "Right", x = 1, y = .5 },
}

local function choose(resize)
  local items = {}
  for _, pos in ipairs(positions) do
    local title = resize and pos.key == "0" and "Fill" or pos.title
    items[#items + 1] = { id = pos.key, title = title }
  end
  return rex.ui.pick { title = resize and "Move and Resize" or "Move", items = items }
end

local function move(_, args)
  local layer = tmux.focused_layer()
  if not layer or layer.kind ~= "floating" then return end
  local key = args.position or choose(args.resize)
  if not key then return end
  for _, pos in ipairs(positions) do
    if key == pos.key then
      local w, h = layer.bounds[3], layer.bounds[4]
      if args.resize then
        w, h = pos.x == .5 and 1 or .5, pos.y == .5 and 1 or .5
      end
      assert(rex.session.resize_layer {
        layer_id = layer.layer_id,
        bounds = { pos.x * (1 - w), pos.y * (1 - h), w, h },
      })
      return
    end
  end
  error("Unknown floating pane position: " .. key, 0)
end

function M.setup()
  rex.action {
    name = "tmux_position_float",
    title = "Position Floating Pane",
    args = { position = "string?", resize = "boolean?" },
    run = move,
  }
  rex.mode("move", { exclusive = true })
  rex.bind("move/escape", "client.mode.exit")
  rex.bind("move/,", "tmux_position_float")
  rex.bind("move/.", "tmux_position_float", { resize = true })
  rex.bind("move/0", "tmux_position_float", { position = "0", resize = true })
  for _, pos in ipairs(positions) do
    if pos.key ~= "0" then
      rex.bind("move/" .. pos.key, "tmux_position_float", { position = pos.key })
      rex.bind("move/alt+" .. pos.key, "tmux_position_float", { position = pos.key, resize = true })
    end
  end
end

return M
