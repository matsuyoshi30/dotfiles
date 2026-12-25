local HOME = os.getenv("HOME")
local BIN = HOME .. "/ghq/github.com/matsuyoshi30/dotfiles/bin"
local TERMINAL = "com.superlogical.terminal"
local SHELL = "com.superlogical.terminal.shell"
-- rex.exec は Rex サーバーの環境で走り、ログインシェルの PATH を持たない
local EXEC_ENV = { PATH = "/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin" }

local function notify(msg)
  rex.exec({ "/usr/bin/osascript", "-e", string.format("display notification %q with title \"Rex\"", msg) })
end

-- サーバーはこの Mac で動くので、client.url.open (Remote Control が要る) ではなく open で開く
local function open_url(url)
  rex.exec({ "/usr/bin/open", url })
end

local function block_method(session_id, block_id, method)
  return rex.call("block.method", { session_id = session_id, block_id = block_id, method = method })
end

-- zsh が OSC 7 を送らないので pwd は空になる。前面プロセスの cwd で代える
local function block_cwd(ctx)
  local p = block_method(ctx.session_id, ctx.block_id, "process")
  if p == nil then return nil end
  if p.foreground and p.foreground.cwd then return p.foreground.cwd end
  for _, a in ipairs(p.ancestors or {}) do
    if a.cwd then return a.cwd end
  end
end

local function git_root(dir)
  if dir == nil then return nil end
  local r = rex.exec({ "git", "-C", dir, "rev-parse", "--show-toplevel" }, { env = EXEC_ENV })
  if r and r.ok then return (r.stdout:gsub("%s+$", "")) end
end

local function current_repo(ctx)
  local root = git_root(block_cwd(ctx))
  if root == nil then notify("フォーカス中のペインは git リポジトリの中にありません") end
  return root
end

local function new_window(ctx, label, layout)
  local w, err = rex.session.new_window{ session_id = ctx.session_id, window_label = label, layout = layout }
  if err ~= nil then error(err, 0) end
  return w
end

local function float(ctx, command, cwd)
  local l, err = rex.session.new_layer{
    session_id = ctx.session_id,
    bounds = { 0.05, 0.05, 0.9, 0.9 },
    focus = true,
    layout = rex.layout.block{ flavor = SHELL, options = { command = command, cwd = cwd } },
  }
  if err ~= nil then error(err, 0) end
  return l
end

-- herdr-switch と同じ優先順位: blocked があれば blocked だけ、無ければ error、その次に done を巡回する
local RANK = { blocked = 3, error = 2, done = 1 }

local function attention_panes()
  local found, best = {}, 0
  local list = rex.call("session.list") or { sessions = {} }
  for _, s in ipairs(list.sessions) do
    -- 別のセッションの view は attach してからでないと 409 になる
    rex.call("session.attach", { session_id = s.session_id })
    local view = rex.session.view{ session_id = s.session_id }
    for _, w in ipairs(view and view.windows or {}) do
      for _, layer in ipairs(w.layers or {}) do
        for _, b in ipairs(layer.blocks or {}) do
          if b.creator_name == TERMINAL then
            local st = block_method(s.session_id, b.block_id, "program_status")
            local rank = 0
            for _, rec in ipairs(st and st.records or {}) do
              rank = math.max(rank, RANK[rec.state] or 0)
            end
            if rank > 0 then
              if rank > best then found, best = {}, rank end
              if rank == best then
                table.insert(found, { session_id = s.session_id, window_id = w.window_id, block_id = b.block_id })
              end
            end
          end
        end
      end
    end
  end
  return found
end

local function jump(p)
  rex.session.focus_block{ session_id = p.session_id, block_id = p.block_id }
  rex.client.queue("session.select", { session_id = p.session_id, window_id = p.window_id })
end

rex.action{
  name = "agent_next",
  title = "次に注意が要るペインへ",
  run = function(ctx)
    local panes = attention_panes()
    if #panes == 0 then
      notify("blocked / error / done のペインはありません")
      return
    end
    local next = 1
    for i, p in ipairs(panes) do
      if p.block_id == ctx.block_id then next = i % #panes + 1 end
    end
    jump(panes[next])
  end,
}

-- メニューバー (swiftbar/rex_agents) から呼ぶ。session.select はクライアントの操作なので、
-- Remote Control が無効だと別セッションへは切り替わらず、フォーカスの移動だけが効く
rex.action{
  name = "agent_jump",
  title = "指定したペインへ",
  args = { session_id = "string", block_id = "string", window_id = "string?" },
  run = function(ctx, args)
    jump(args)
  end,
}

rex.action{
  name = "run_picker",
  title = "セッション・リポジトリを選んで開く",
  run = function(ctx)
    float(ctx, { BIN .. "/rex-pick-run" }, HOME)
  end,
}

rex.action{
  name = "open_pr",
  title = "フォーカス中のペインのブランチの PR を開く",
  run = function(ctx)
    local root = current_repo(ctx)
    if root == nil then return end
    local r = rex.exec({ "gh", "pr", "view", "--json", "url", "--jq", ".url" }, { cwd = root, env = EXEC_ENV, timeout = 15 })
    if not (r and r.ok) or r.stdout == "" then
      notify("このブランチの PR が見つかりません")
      return
    end
    open_url((r.stdout:gsub("%s+$", "")))
  end,
}

rex.action{
  name = "diff_tab",
  title = "フォーカス中のペインのリポジトリの差分をタブで開く",
  run = function(ctx)
    local root = current_repo(ctx)
    if root == nil then return end
    new_window(ctx, "diff", rex.layout.block{
      flavor = SHELL,
      options = { command = { "git", "-c", "color.ui=always", "--no-pager", "diff", "HEAD" }, cwd = root, exit = { on_completion = false } },
    })
  end,
}

rex.action{
  name = "lazygit_float",
  title = "フォーカス中のペインのリポジトリで lazygit を浮かべる",
  run = function(ctx)
    local root = current_repo(ctx)
    if root == nil then return end
    float(ctx, { "lazygit" }, root)
  end,
}

rex.action{
  name = "board",
  title = "agent-sessions のボードを開く",
  run = function(ctx)
    float(ctx, { BIN .. "/rex-board" }, HOME)
  end,
}

rex.action{
  name = "markdown_viewer",
  title = "フォーカス中のペインのリポジトリとメモから Markdown を選んで右に開く",
  run = function(ctx)
    local root = current_repo(ctx)
    if root == nil then return end
    local _, err = rex.session.new_split{
      session_id = ctx.session_id,
      anchor_id = ctx.block_id,
      direction = "horizontal",
      side = "after",
      focus = true,
      layout = rex.layout.block{ flavor = SHELL, options = { command = { BIN .. "/rex-pick-md" }, cwd = root } },
    }
    if err ~= nil then error(err, 0) end
  end,
}

rex.mode("tools", { exclusive = true })
rex.bind("cmd+j", "client.mode.enter", { name = "tools", once = true })
rex.bind("tools/j", "agent_next")
rex.bind("tools/r", "run_picker")
rex.bind("tools/p", "open_pr")
rex.bind("tools/a", "board")
rex.bind("tools/v", "diff_tab")
rex.bind("tools/g", "lazygit_float")
rex.bind("tools/m", "markdown_viewer")
