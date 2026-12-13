#!/usr/bin/env bash
#<xbar.title>Rex Agents</xbar.title>
#<xbar.desc>Rex のペインが報告する状態 (入力待ち・失敗・完了・作業中・待機) を一覧にし、押すとそのペインへ飛ぶ</xbar.desc>
#<xbar.dependencies>rex,jq</xbar.dependencies>
set -uo pipefail

export PATH="$HOME/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS:/opt/homebrew/bin:/usr/bin:/bin"
AGENTS_LUA="$HOME/ghq/github.com/matsuyoshi30/dotfiles/rex/agents.lua"
JUMP="$HOME/ghq/github.com/matsuyoshi30/dotfiles/bin/rex-jump"

if ! PANES=$(rex --autostart=false do "$AGENTS_LUA" 2>/dev/null) || [ -z "$PANES" ]; then
  echo "Rex ? | sfimage=terminal"
  echo "---"
  echo "Rex サーバーに接続できません"
  exit 0
fi

jq -r --arg jump "$JUMP" '
  def count(s): map(select(.state == s)) | length;
  def pane_name: (.title // "" | if . == "" then null else . end) // (.window | select(test("^Window [0-9a-f]+$") | not)) // (.cwd // "" | split("/") | last) // "?";
  def clean: gsub("[|\n]"; " ") | if length > 60 then .[0:59] + "…" else . end;
  def header(s; name; icon):
    map(select(.state == s)) as $p
    | if ($p | length) == 0 then empty else
        "\(name) (\($p | length)) | sfimage=\(icon) size=12 refresh=true",
        ($p[] | "\(pane_name | clean)  ·  \(.session) | bash=\"\($jump)\" param1=\(.session_id) param2=\(.block_id) param3=\(.window_id) terminal=false"
          + (if (.msg // "") != "" then " tooltip=\"\(.msg | gsub("\""; "'"'"'") | clean)\"" else "" end))
      end;
  (count("blocked")) as $b | (count("error")) as $e | (count("done")) as $d
  | ((if $b > 0 then "✋\($b) " else "" end) + (if $e > 0 then "✗\($e) " else "" end) + (if $d > 0 then "✓\($d)" else "" end)) as $title
  | (if $title == "" then " | sfimage=terminal" else "\($title) | sfimage=terminal" end),
    "---",
    header("blocked"; "Blocked"; "hand.raised"),
    header("error"; "Error"; "xmark.octagon"),
    header("done"; "Done"; "checkmark.circle"),
    header("working"; "Working"; "circle.dotted"),
    header("idle"; "Idle"; "moon.zzz"),
    "---",
    "Refresh | refresh=true"
' <<<"$PANES"
