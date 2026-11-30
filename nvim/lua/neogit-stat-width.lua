-- Work around truncated stat paths breaking Enter in NeogitCommitView.
-- Uses Neogit internals; recheck this patch when updating Neogit.
local M = {}
local installed = false

function M.setup()
  if installed then
    return
  end

  local cli = require("neogit.lib.git.cli")
  local cli_mt = getmetatable(cli)
  assert(
    type(cli_mt) == "table" and type(cli_mt.__index) == "function",
    "Neogit stat-width workaround: unexpected CLI implementation"
  )

  local original_cli_index = cli_mt.__index
  local patched_cli_mt = vim.tbl_extend("force", {}, cli_mt)
  patched_cli_mt.__index = function(self, command)
    local builder = original_cli_index(self, command)
    if command ~= "show" then
      return builder
    end

    local builder_mt = getmetatable(builder)
    assert(
      type(builder_mt) == "table" and type(builder_mt.__index) == "function",
      "Neogit stat-width workaround: unexpected command builder"
    )

    local original_builder_index = builder_mt.__index
    local patched_builder_mt = vim.tbl_extend("force", {}, builder_mt)
    local width_added = false
    patched_builder_mt.__index = function(command_builder, field)
      local result = original_builder_index(command_builder, field)
      if field == "stat" and not width_added then
        command_builder.args("--stat-width=1000")
        width_added = true
      end
      return result
    end

    return setmetatable(builder, patched_builder_mt)
  end

  setmetatable(cli, patched_cli_mt)
  installed = true
end

return M
