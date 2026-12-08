-- Tmux-style bindings for Rex.
-- Reload with: rex config reload
-- Shifted symbols are written as shift+<unshifted key>, e.g. $ is shift+4.

-- bind() swallows the keys even when the action can't run; see helpers.lua.
local bind = require("helpers").bind

-- Windows ≈ tabs
bind("ctrl+b>c", "client.tab.new")
rex.bind("ctrl+b>shift+c", "new_named_tab")          -- defined in helpers.lua
bind("ctrl+b>f", "pane.go_to")                      -- find window
bind("ctrl+b>n", "client.tab.next")
bind("ctrl+b>p", "client.tab.previous")
-- rex.bind("ctrl+b>l", "last_tab")                 -- disabled, see helpers.lua
bind("ctrl+b>shift+7", "client.tab.close")          -- &
bind("ctrl+b>,", "client.tab.rename")
bind("ctrl+b>shift+,", "client.tab.move.backward")  -- <
bind("ctrl+b>shift+.", "client.tab.move.forward")   -- >
for i = 1, 9 do
  bind("ctrl+b>" .. i, "client.tab.goto", { index = i })
end

-- Panes
bind("ctrl+b>shift+5", "pane.split", { direction = "right" })  -- %
bind("ctrl+b>shift+'", "pane.split", { direction = "down" })   -- "
bind("ctrl+b>v", "pane.split", { direction = "right" })
bind("ctrl+b>h", "pane.split", { direction = "down" })
bind("ctrl+b>o", "pane.focus_next")
bind("ctrl+b>z", "pane.zoom")
bind("ctrl+b>x", "pane.close")
bind("ctrl+b>space", "pane.balance")
bind("ctrl+b>shift+f", "pane.new_floating")
bind("ctrl+b>shift+1", "pane.move_to_new_tab")      -- ! (break-pane)
bind("ctrl+b>shift+[", "pane.move.left")            -- {
bind("ctrl+b>shift+]", "pane.move.right")           -- }

-- Pane focus: alt+hjkl without prefix, or prefix + arrows
bind("alt+h", "pane.focus.left")
bind("alt+j", "pane.focus.down")
bind("alt+k", "pane.focus.up")
bind("alt+l", "pane.focus.right")
bind("ctrl+b>left", "pane.focus.left")
bind("ctrl+b>down", "pane.focus.down")
bind("ctrl+b>up", "pane.focus.up")
bind("ctrl+b>right", "pane.focus.right")

-- Sessions
bind("ctrl+b>s", "session.next")
bind("ctrl+b>w", "session.switch")
bind("ctrl+b>d", "session.collapse")
bind("ctrl+b>shift+n", "session.new")
bind("ctrl+b>shift+4", "session.rename")            -- $
bind("ctrl+b>shift+9", "session.previous")          -- (
bind("ctrl+b>shift+0", "session.next")              -- )
bind("ctrl+b>shift+x", "session.close")

-- Resize mode (tmux-style prefix r, then arrows or hjkl; escape/enter exits)
bind("ctrl+b>r", "client.mode.enter", { name = "resize" })
rex.mode("resize", { exclusive = true })
rex.bind("resize/left", "pane.resize", { direction = "left" })
rex.bind("resize/right", "pane.resize", { direction = "right" })
rex.bind("resize/up", "pane.resize", { direction = "up" })
rex.bind("resize/down", "pane.resize", { direction = "down" })
rex.bind("resize/h", "pane.resize", { direction = "left" })
rex.bind("resize/j", "pane.resize", { direction = "down" })
rex.bind("resize/k", "pane.resize", { direction = "up" })
rex.bind("resize/l", "pane.resize", { direction = "right" })
rex.bind("resize/enter", "client.mode.exit")

-- Copy mode and misc
bind("ctrl+b>[", "pane.copy_mode.enter")
bind("ctrl+shift+c", "pane.copy")
bind("ctrl+shift+v", "pane.paste")
bind("ctrl+b>shift+;", "client.palette.toggle")     -- :
bind("ctrl+b>shift+/", "client.key_hints.show")     -- ?

-- Send a literal ctrl+b to the terminal (for vim, less, etc.)
rex.bind("ctrl+b>ctrl+b", "pane.send_key", { key = "ctrl+b" })
