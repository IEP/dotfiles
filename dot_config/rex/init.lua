-- Open git-diff-view's TUI for the repo of the focused pane, in a new tab.
rex.action{
  name     = "git_diff_view",
  title    = "Git Diff View",
  keywords = "git diff review",
  run      = function(ctx, args)
    -- Ask the focused terminal for its working directory.
    local cwd
    if ctx.block_id then
      local ok, r = pcall(rex.block.call, "com.superlogical.terminal", "pwd",
        { block_id = ctx.block_id })
      if ok and type(r) == "table" and r.pwd and r.pwd ~= "" then cwd = r.pwd end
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
