-- Labels each Rex session with the name of the git repository that all of its
-- panes are in. Worktrees of one repository count as the same repository.
--
-- The script only changes a label that Rex chose or that the script set. If
-- the panes stop sharing one repository, it restores the label Rex chose.
--
-- Run it with: rex do repo-names.lua --all

local TERMINAL = "com.superlogical.terminal"
local DEBOUNCE_SECONDS = 0.3

local state_dir = (os.getenv("XDG_STATE_HOME") or (os.getenv("HOME") .. "/.local/state")) .. "/rex"
local state_file = state_dir .. "/repo-names.json"

-- state[session_id] = { default = <label Rex chose>, set = <label this script set> }
--
-- Rex does not say whether a label is the one it chose. The script learns the
-- default label from session_created, and from the result of a restore. A
-- session that existed before the script first ran has no entry, so the script
-- never changes its label.
local state = {}
local pending = {}

local function load_state()
  local f = io.open(state_file, "r")
  if not f then
    return
  end
  local text = f:read("*a")
  f:close()
  local decoded, err = rex.json.decode(text)
  if decoded == nil then
    error("cannot decode " .. state_file .. ": " .. tostring(err))
  end
  state = decoded
end

local function save_state()
  local text = assert(rex.json.encode(state, { indent = true }))
  local tmp = state_file .. ".tmp"
  local f = assert(io.open(tmp, "w"))
  assert(f:write(text))
  assert(f:close())
  assert(os.rename(tmp, state_file))
end

-- Returns the absolute git common dir of dir and the repository name, or nil
-- if dir is not in a git repository.
local function repo_of(dir)
  local r, err = rex.exec(
    { "git", "rev-parse", "--path-format=absolute", "--git-common-dir" },
    { cwd = dir, timeout = 5 }
  )
  if not r then
    rex.log("warn", "git did not run: " .. tostring(err))
    return nil
  end
  if not r.ok then
    return nil
  end
  local common = r.stdout:gsub("%s+$", ""):gsub("/+$", "")
  local base = common:match("([^/]+)$")
  if base == ".git" then
    -- A normal checkout: <repo>/.git
    return common, common:match("([^/]+)/%.git$")
  end
  -- A bare repository, such as <repo>.git, or a submodule: .git/modules/<repo>
  return common, (base:gsub("%.git$", ""))
end

-- Returns the repository name if every pane in the view is a terminal in the
-- same repository. Otherwise returns nil.
local function shared_repo(sid, view)
  local common, name
  for _, window in ipairs(view.windows or {}) do
    for _, layer in ipairs(window.layers or {}) do
      for _, block in ipairs(layer.blocks or {}) do
        if block.creator_name ~= TERMINAL then
          return nil
        end
        local p, err = rex.block.call(TERMINAL, "process", { session_id = sid, block_id = block.block_id })
        if not p then
          rex.log("warn", "process " .. block.block_id .. ": " .. tostring(err))
          return nil
        end
        local cwd = p.foreground and p.foreground.cwd
        if not cwd then
          return nil
        end
        local c, n = repo_of(cwd)
        if not c or (common and c ~= common) then
          return nil
        end
        common, name = c, n
      end
    end
  end
  return name
end

local function set_label(sid, label)
  local _, err = rex.session.set_label{ session_id = sid, label = label }
  if err then
    rex.log("warn", "set_label " .. sid .. ": " .. tostring(err))
    return false
  end
  return true
end

local function update(sid)
  local st = state[sid]
  if not st then
    return
  end
  local view, err = rex.session.view{ session_id = sid }
  if not view then
    rex.log("warn", "view " .. sid .. ": " .. tostring(err))
    return
  end
  local current = view.label
  local ours = current == st.set
  if not ours and current ~= st.default then
    return
  end

  local repo = shared_repo(sid, view)
  if repo then
    if current ~= repo and set_label(sid, repo) then
      st.set = repo
      save_state()
    end
  elseif ours then
    if set_label(sid, "") then
      local restored = rex.session.view{ session_id = sid }
      st.set = nil
      st.default = restored and restored.label or st.default
      save_state()
    end
  end
end

local function schedule(sid)
  if not sid or not state[sid] then
    return
  end
  if pending[sid] then
    pending[sid]:cancel()
  end
  pending[sid] = rex.after(DEBOUNCE_SECONDS, function()
    pending[sid] = nil
    update(sid)
  end)
end

local function attach(sid)
  local _, err = rex.session.attach{ session_id = sid }
  if err then
    rex.log("warn", "attach " .. sid .. ": " .. tostring(err))
  end
end

rex.on("session_created", function(ctx, ev)
  local sid = ev.session.session_id
  state[sid] = { default = ev.session.label }
  save_state()
  attach(sid)
  schedule(sid)
end)

rex.on("session_destroyed", function(ctx, ev)
  if state[ev.session_id] then
    state[ev.session_id] = nil
    save_state()
  end
end)

rex.on("session_view_changed", function(ctx)
  schedule(ctx.session_id)
end)

rex.on("terminal.process_changed", function(ctx)
  schedule(ctx.session_id)
end)

local r, err = rex.exec({ "mkdir", "-p", state_dir })
if not (r and r.ok) then
  error("cannot create " .. state_dir .. ": " .. tostring(err or r.stderr))
end
load_state()

local list = assert(rex.call("session.list"))
local live = {}
for _, s in ipairs(list.sessions) do
  live[s.session_id] = true
  attach(s.session_id)
end
for sid in pairs(state) do
  if not live[sid] then
    state[sid] = nil
  end
end
save_state()
for sid in pairs(state) do
  schedule(sid)
end
