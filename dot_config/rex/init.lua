-- Rex configuration.

---------------------------------------------------------------------------
-- Tab commands: run a program in a new tab, in the focused pane's directory.
---------------------------------------------------------------------------

local HOME = os.getenv("HOME")

-- Rex doesn't read ~/.zshrc, so give launched programs (and the programs
-- they start) the PATH an interactive shell would have.
local PATH = table.concat({
  HOME .. "/.bun/bin",
  HOME .. "/.local/bin",
  HOME .. "/go/bin",
  HOME .. "/.cargo/bin",
  "/opt/homebrew/bin",
  "/opt/homebrew/sbin",
  "/usr/local/bin",
  "/usr/bin",
  "/bin",
  "/usr/sbin",
  "/sbin",
}, ":")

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
