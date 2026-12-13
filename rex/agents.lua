-- rex do で走らせ、状態を報告しているターミナルのペインを JSON の配列で返す。swiftbar/rex_agents が読む。
local TERMINAL = "com.superlogical.terminal"
local RANK = { blocked = 5, error = 4, done = 3, working = 2, idle = 1 }

local panes = {}
local list = rex.call("session.list") or { sessions = {} }
for _, s in ipairs(list.sessions) do
  -- スクリプトから別のセッションの view を取るには attach が要る
  rex.session.attach{ session_id = s.session_id }
  local view = rex.session.view{ session_id = s.session_id }
  for _, w in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(w.layers or {}) do
      for _, b in ipairs(layer.blocks or {}) do
        if b.creator_name == TERMINAL then
          local st = rex.call("block.method", { session_id = s.session_id, block_id = b.block_id, method = "program_status" })
          local top
          for _, rec in ipairs(st and st.records or {}) do
            if top == nil or (RANK[rec.state] or 0) > (RANK[top.state] or 0) then top = rec end
          end
          if top and RANK[top.state] then
            local title = rex.call("block.method", { session_id = s.session_id, block_id = b.block_id, method = "title" })
            local proc = rex.call("block.method", { session_id = s.session_id, block_id = b.block_id, method = "process" })
            table.insert(panes, {
              title = title and title.title,
              cwd = proc and proc.foreground and proc.foreground.cwd,
              pid = proc and proc.foreground and proc.foreground.pid,
              session_id = s.session_id,
              session = s.label,
              window_id = w.window_id,
              window = w.label,
              block_id = b.block_id,
              state = top.state,
              rank = RANK[top.state],
              app = top.effective_app or top.app,
              msg = top.msg,
            })
          end
        end
      end
    end
  end
end
table.sort(panes, function(a, b) return a.rank > b.rank end)
return panes
