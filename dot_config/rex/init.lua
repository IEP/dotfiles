-- Open git-diff-view's TUI for the repo of the focused pane, in a new tab.
rex.action{
  name     = "git_diff_view",
  title    = "Git Diff View",
  keywords = "git diff review",
  run      = function(ctx, args)
    -- Work out the focused terminal's directory. A shell reports it (pwd),
    -- but a program started directly, such as claude, doesn't, so fall back
    -- to the working directory of the process running in the terminal.
    local term = "com.superlogical.terminal"
    local function call(method)
      local ok, r = pcall(rex.block.call, term, method, { block_id = ctx.block_id })
      if ok and type(r) == "table" then return r end
    end
    local cwd
    if ctx.block_id then
      local p = call("pwd")
      if p and p.pwd and p.pwd ~= "" then cwd = p.pwd end
      if not cwd then
        local proc = call("process") or {}
        local fg, child = proc.foreground or {}, proc.child or {}
        cwd = fg.cwd or child.cwd
      end
    end

    -- Fail loudly instead of opening a tab that exits straight away.
    local r = rex.exec({ "git", "rev-parse", "--show-toplevel" },
      { cwd = cwd or os.getenv("HOME"), timeout = 5 })
    if r == nil or not r.ok then
      error("Git Diff View: not a git repository: " .. (cwd or "~"), 0)
    end

    local w, err = rex.session.new_window{
      layout = rex.layout.block{
        flavor  = "com.superlogical.terminal.shell",
        options = {
          command = { os.getenv("HOME") .. "/.bun/bin/git-diff-view", "--tui" },
          cwd     = cwd,
        },
      },
    }
    if err ~= nil then error(err, 0) end
    return { window_id = w.window_id }
  end,
}

rex.bind("cmd+shift+g", "git_diff_view")
