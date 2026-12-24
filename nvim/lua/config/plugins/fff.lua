local function get_visual_selection()
  local vmode = vim.fn.mode()
  if not vmode:match("[vV\22]") then
    vmode = vim.fn.visualmode()
  end
  if not vmode:match("[vV\22]") then
    vmode = "v"
  end

  local lines = vim.fn.getregion(vim.fn.getpos("v"), vim.fn.getcurpos(), {
    type = vmode,
  })
  return vim.trim(table.concat(lines, " "):gsub("%s+", " "))
end

local function grep_current_word_or_selection()
  local mode = vim.fn.mode()
  local query = ""

  if mode:match("[vV\22]") then
    query = get_visual_selection()
    local esc = vim.api.nvim_replace_termcodes("<ESC>", true, false, true)
    vim.api.nvim_feedkeys(esc, "nx", false)
  else
    query = vim.fn.expand("<cword>")
  end

  require("fff").live_grep({ query = query })
end

local function fff_layout_width(columns)
  if columns < 24 then
    return 1
  end

  return 0.8
end

local function fff_layout_height(_, lines)
  if lines < 10 then
    return 1
  end

  return 0.8
end

local function fff_preview_position(columns, lines)
  if lines < 14 then
    return "right"
  end

  if columns < 130 then
    return "top"
  end

  return "right"
end

local function fff_preview_size(columns, lines)
  if lines < 14 then
    return columns < 80 and 0.33 or 0.4
  end

  return 0.5
end

-- Load the profile's Lua code with its matching native library. Without Nix,
-- lazy.nvim can still use the pinned Git checkout.
local nix_fff = vim.uv.fs_realpath(vim.fn.expand("~/.nix-profile/lua/fff.lua"))

return {
  {
    "dmtrKovalenko/fff.nvim",
    dir = nix_fff and vim.fn.fnamemodify(nix_fff, ":h:h"),
    opts = { -- (optional)
      debug = {
        enabled = false, -- we expect your collaboration at least during the beta
        show_scores = true, -- to help us optimize the scoring system, feel free to share your scores!
      },
      layout = {
        width = fff_layout_width,
        height = fff_layout_height,
        preview_position = fff_preview_position,
        preview_size = fff_preview_size,
        flex = false,
      },
      hl = {
        normal = "NormalFloat",
        border = "FloatBorder",
        title = "FloatTitle",
        selected = "FFFSelected",
        selected_active = "FFFSelectedActive",
      },
    },
    -- No need to lazy-load with lazy.nvim.
    -- This plugin initializes itself lazily.
    lazy = false,
    keys = {
      {
        "ff", -- try it if you didn't it is a banger keybinding for a picker
        function()
          require("fff").find_files()
        end,
        desc = "FFFind files",
      },
      {
        "fg",
        function()
          require("fff").live_grep()
        end,
        desc = "LiFFFe grep",
      },
      {
        "fz",
        function()
          require("fff").live_grep({
            grep = {
              modes = { "fuzzy", "plain" },
            },
          })
        end,
        desc = "Live fffuzy grep",
      },
      {
        "fw",
        grep_current_word_or_selection,
        mode = { "n", "x" },
        desc = "Search current word or selection",
      },
    },
  },
}
