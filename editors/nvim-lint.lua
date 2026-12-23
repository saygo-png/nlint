-- The parser of a linter for nvim-lint (https://github.com/mfussenegger/nvim-lint), reading
-- nlint's JSON. Use it with cmd = "nlint", args = { "--json" }, stdin = false and ignore_exitcode = true, as nlint
-- exits with 1 when it finds something. In nixvim, it's the parser.__raw of plugins.lint.customLinters.nlint.
function(output, bufnr)
  local severities = {
    error = vim.diagnostic.severity.ERROR,
    warning = vim.diagnostic.severity.WARN,
    hint = vim.diagnostic.severity.HINT,
  }
  -- nlint counts columns in characters from 1, Neovim in bytes from 0.
  local function byte(line, column)
    local text = vim.api.nvim_buf_get_lines(bufnr, line - 1, line, false)[1] or ""
    local index = vim.fn.byteidx(text, column - 1)
    return index < 0 and #text or index
  end
  local diagnostics = {}
  for _, item in ipairs(#output > 0 and vim.json.decode(output) or {}) do
    local suggestion = item.to ~= vim.NIL and ("\n" .. item.from .. "\n→ " .. item.to) or ""
    table.insert(diagnostics, {
      lnum = item.startLine - 1,
      col = byte(item.startLine, item.startColumn),
      end_lnum = item.endLine - 1,
      end_col = byte(item.endLine, item.endColumn),
      severity = severities[item.severity:lower()],
      source = "nlint",
      code = item.hint,
      message = item.why .. suggestion,
    })
  end
  return diagnostics
end
