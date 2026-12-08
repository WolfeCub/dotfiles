-- Helpers for init.lua.

local M = {}

-- A binding straight to a client action is skipped when the action can't run
-- (e.g. next tab with only one tab), and the keys leak to the terminal as ^B n.
-- Binding a Lua action (rex.action) instead always swallows the keys, like
-- tmux does; the Lua action just queues the real client action. Client
-- actions can only be queued from a rex.action, not a key-handler function.
rex.action({
  name = "quiet",
  title = "Run Client Action",
  run = function(_, a)
    rex.client.queue(a.action, a.args or {})
  end,
})

function M.bind(keys, action, args)
  rex.bind(keys, "quiet", { action = action, args = args })
end

-- Prompt for a name, create a tab with that label, and switch to it.
rex.action({
  name = "new_named_tab",
  title = "New Named Tab",
  run = function(ctx)
    local name = rex.ui.input({ title = "Name of new tab" })
    if not name or name == "" then return end
    local win = rex.call("session.new_window", {
      session_id = ctx.session_id,
      window_label = name,
      layout = { block = { flavor = "com.superlogical.terminal.shell" } },
    })
    rex.client.queue("session.select", { session_id = ctx.session_id, window_id = win.window_id })
  end,
})

-- Toggle to the previously active tab, like tmux's last-window. Remembers
-- the current and previous window per session as the active window changes.
-- Disabled: rex.on handlers in init.lua don't run yet (as of 1.0.2-preview.2).
-- local current, previous = {}, {}
--
-- rex.on("active_window_changed", function(ctx, ev)
--   local sid = ctx.session_id
--   if current[sid] and current[sid] ~= ev.window_id then
--     previous[sid] = current[sid]
--   end
--   current[sid] = ev.window_id
-- end)
--
-- rex.action({
--   name = "last_tab",
--   title = "Last Tab",
--   run = function(ctx)
--     local win = previous[ctx.session_id]
--     if win then
--       rex.client.queue("session.select", { session_id = ctx.session_id, window_id = win })
--     end
--   end,
-- })

return M
