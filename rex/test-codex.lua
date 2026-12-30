-- Run with `rex do ./rex/test-codex.lua`.
local footer_id = require("codex").footer_id
local id = "01234567-89ab-7cde-8fab-0123456789ab"
local status = "  GPT-6.3 Astra persistent · Context 20% left · ~/projects · "
local hints = "\n  ← for agents · ? for shortcuts"

local function expect(text, expected, shortened)
  local value, partial = footer_id(text)
  assert(value == expected and partial == shortened, text)
end

expect(status .. id .. hints, id, false)
expect(status .. id .. " · Main [def…" .. hints, id, false)
expect(status .. id:upper() .. "    ⚠ 5 warnings", id, false)
expect(status .. "01234567-89ab… · Main", "01234567-89ab", true)
expect(status .. "0123456…", nil)
expect(status .. id .. "0 · Main", nil)
expect("  Mentioned in the conversation · " .. id .. hints, nil)
expect(status .. id .. "\nnew message\n› prompt" .. hints, nil)
return "Codex footer checks passed"
