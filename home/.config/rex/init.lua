-- Rex can't run rex.on handlers in init.lua yet, so the session naming
-- watcher runs as a "rex do" script. supervise.sh ties its life to this server
-- and to this load of the config.

-- The directory of this file, found the same way Rex finds it.
local here = os.getenv("REX_CONFIG") and os.getenv("REX_CONFIG"):match("^(.*)/[^/]*$")
  or (os.getenv("XDG_CONFIG_HOME") or (os.getenv("HOME") .. "/.config")) .. "/rex"
local state_dir = (os.getenv("XDG_STATE_HOME") or (os.getenv("HOME") .. "/.local/state")) .. "/rex"

local mkdir = assert(rex.exec({ "mkdir", "-p", state_dir }))
assert(mkdir.ok, mkdir.stderr)

assert(rex.exec.start({
  "/bin/sh", here .. "/supervise.sh", state_dir, "repo-names", here .. "/repo-names.lua", "--all",
}, { detach = true }))
