#!/usr/bin/env bash
#<xbar.title>Disk Free</xbar.title>
#<xbar.desc>データボリュームの空き容量を表示し、閾値を下回ると色で警告する</xbar.desc>
#<swiftbar.hideAbout>true</swiftbar.hideAbout>
#<swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
set -euo pipefail

WARN_GB=30
CRIT_GB=10

read -r total avail < <(df -k /System/Volumes/Data | awk 'NR==2 {print $2, $4}')
gb() { awk -v k="$1" 'BEGIN {printf "%.1f", k / 1024 / 1024}'; }
avail_gb=$(gb "$avail")
pct=$(((total - avail) * 100 / total))

style=""
if ((avail < CRIT_GB * 1024 * 1024)); then
  style=" color=#ff453a sfcolor=#ff453a"
elif ((avail < WARN_GB * 1024 * 1024)); then
  style=" color=#ff9f0a sfcolor=#ff9f0a"
fi

echo "${avail_gb%.*}G | sfimage=internaldrive${style}"
echo "---"
echo "空き $(gb "$avail") GB / 全体 $(gb "$total") GB (使用 ${pct}%)"
echo "ストレージ設定を開く | href=x-apple.systempreferences:com.apple.settings.Storage"
echo "Refresh | refresh=true"
