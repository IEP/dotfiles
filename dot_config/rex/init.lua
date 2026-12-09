-- Rex configuration.

---------------------------------------------------------------------------
-- Tab commands: run a program in a new tab, in the focused pane's directory.
---------------------------------------------------------------------------

local HOME = os.getenv("HOME")

-- Rex doesn't read ~/.zshrc, so ask the login shell for the PATH a new
-- terminal tab would have. Starting the shell is slow, so it's done once and
-- cached until `rex config reload`. The markers skip anything the shell's
-- startup files print.
local login_path
local function shell_path()
  if login_path then return login_path end
  local shell = os.getenv("SHELL") or "/bin/zsh"
  local r = rex.exec({ shell, "-lic", 'printf "__REXPATH__%s__END__" "$PATH"' },
    { cwd = HOME, timeout = 15 })
  local p = r and r.ok and r.stdout and r.stdout:match("__REXPATH__(.-)__END__")
  if p and p ~= "" then
    login_path = p
    return p
  end
  return os.getenv("PATH") or "/usr/bin:/bin:/usr/sbin:/sbin"
end

local TERMINAL = "com.superlogical.terminal"

-- The focused terminal's directory. A shell reports it (pwd), but a program
-- started directly, such as claude, doesn't, so fall back to the working
-- directory of the process running in the terminal.
local function focused_cwd(ctx)
  if not ctx.block_id then return nil end
  local function call(method)
    local ok, r = pcall(rex.block.call, TERMINAL, method, { block_id = ctx.block_id })
    if ok and type(r) == "table" then return r end
  end
  local p = call("pwd")
  if p and p.pwd and p.pwd ~= "" then return p.pwd end
  local proc = call("process") or {}
  return (proc.foreground or {}).cwd or (proc.child or {}).cwd
end

local function title_from(name)
  return (name:gsub("_", " "):gsub("(%a)(%w*)", function(a, b) return a:upper() .. b end))
end

-- Define an action that opens `command` in a new tab.
--
--   tab_command{
--     name    = "git_diff_view",                -- action name: a-z, 0-9, _
--     command = { "git-diff-view", "--tui" },   -- program and its arguments
--     key     = "cmd+shift+g",                  -- optional shortcut
--     title   = "Git Diff View",                -- optional, derived from name
--     git     = true,                           -- optional, require a git repo
--   }
local function tab_command(spec)
  assert(spec.name and spec.command, "tab_command needs name and command")
  local title = spec.title or title_from(spec.name)

  rex.action{
    name     = spec.name,
    title    = title,
    keywords = spec.keywords or table.concat(spec.command, " "),
    run      = function(ctx, args)
      local cwd = focused_cwd(ctx) or HOME
      local PATH = shell_path()
      local env = { PATH = PATH }

      -- Fail loudly instead of opening a tab that exits straight away.
      local found = rex.exec({ "/bin/sh", "-c", 'command -v "$1"', "_", spec.command[1] },
        { env = env, timeout = 5 })
      if found == nil or not found.ok then
        error(title .. ": command not found: " .. spec.command[1], 0)
      end
      if spec.git then
        local r = rex.exec({ "git", "rev-parse", "--show-toplevel" },
          { cwd = cwd, env = env, timeout = 5 })
        if r == nil or not r.ok then
          error(title .. ": not a git repository: " .. cwd, 0)
        end
      end

      local argv = { "/usr/bin/env", "PATH=" .. PATH }
      for _, a in ipairs(spec.command) do argv[#argv + 1] = a end

      local w, err = rex.session.new_window{
        layout = rex.layout.block{
          flavor  = TERMINAL .. ".shell",
          options = {
            command = argv,
            cwd     = cwd,
          },
        },
      }
      if err ~= nil then error(err, 0) end
      return { window_id = w.window_id }
    end,
  }

  if spec.key then rex.bind(spec.key, spec.name) end
end

---------------------------------------------------------------------------
-- Commands
---------------------------------------------------------------------------

tab_command{
  name    = "git_diff_view",
  command = { "git-diff-view", "--tui" },
  key     = "cmd+shift+g",
  git     = true,
}

tab_command{
  name    = "nvim",
  title   = "Neovim",
  command = { "nvim" },
  key     = "cmd+shift+e",
}
