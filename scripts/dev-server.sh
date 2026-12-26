#!/usr/bin/env bash
# The always-on dev servers, systemd user services on the tailnet address (restarted on failure, started at boot):
#   disp-files  the main checkout's files, untracked ones too, with listings and no caching   port 5180
#   disp-site   the website's vite dev server                                                 port 5174
# no argument: each server's state and URL · install: write the units and (re)start both
# restart [unit] · logs [unit]
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
units="$HOME/.config/systemd/user"
name=$(tailscale status --json | python -c 'import json, sys; print(json.load(sys.stdin)["Self"]["DNSName"].rstrip("."))')
url() { echo "http://$name:$1/"; }

unit() { # name, description, memory cap, working dir, pre-start command, command, environment
  cat >"$units/$1.service" <<EOF
[Unit]
Description=$2
After=network-online.target

[Service]
Environment=PATH=%h/.nix-profile/bin:/etc/profiles/per-user/%u/bin:/run/current-system/sw/bin:/run/wrappers/bin
WorkingDirectory=$4
${7:+Environment=$7}
${5:+ExecStartPre=$5}
ExecStart=$6
Restart=always
RestartSec=10
MemoryMax=$3

[Install]
WantedBy=default.target
EOF
}

local_proxy() { # base-unit, port, tailnet-host
  local proxyd="/run/current-system/sw/lib/systemd/systemd-socket-proxyd"
  [ -x "$proxyd" ] || proxyd="/usr/lib/systemd/systemd-socket-proxyd"
  [ -x "$proxyd" ] || return 0
  cat >"$units/$1-local.socket" <<EOF
[Unit]
Description=$1 localhost loopback socket (agent access)

[Socket]
ListenStream=127.0.0.1:$2

[Install]
WantedBy=sockets.target
EOF
  cat >"$units/$1-local.service" <<EOF
[Unit]
Description=$1 localhost loopback proxy (127.0.0.1:$2 -> $3:$2)
Requires=$1.service $1-local.socket
After=$1.service $1-local.socket

[Service]
ExecStart=$proxyd $3:$2
EOF
}

case "${1:-}" in
  install)
    host=$(tailscale ip -4 | head -1)
    mkdir -p "$units"
    python "$root/scripts/web-compiler.py" --ensure
    unit disp-files "disp repo files (tailnet)" 256M "$root" "" "$(command -v python) $root/scripts/serve.py $host 5180 $root"
    unit disp-site "disp website dev server (tailnet)" 2G "$root/website" \
      "/bin/sh -c 'if [ -L .svelte-kit ]; then rm .svelte-kit; fi && rm -rf node_modules/.vite && $(command -v npm) run pages && ./node_modules/.bin/svelte-kit sync'" \
      "$root/website/node_modules/.bin/vite dev --host $host --port 5174 --strictPort" \
      "DISP_DEV_HOSTS=$(hostname),$name,disp.tn.zyancraft.net,localhost,127.0.0.1"
    local_proxy disp-files 5180 "$host"
    local_proxy disp-site 5174 "$host"
    systemctl --user daemon-reload
    systemctl --user enable disp-files disp-site disp-files-local.socket disp-site-local.socket
    systemctl --user restart disp-files disp-site
    systemctl --user start disp-files-local.socket disp-site-local.socket
    exec "$0" ;;
  restart)
    if [[ "${2:-disp-site}" == "disp-site" ]]; then
      python "$root/scripts/web-compiler.py" --ensure
    fi
    systemctl --user restart ${2:-disp-files disp-site} ;;
  logs) journalctl --user -u "${2:-disp-site}" -n 50 --no-pager ;;
  "")
    for s in disp-files:5180 disp-site:5174; do
      printf '%-11s %-9s %s  (local: http://127.0.0.1:%s/)\n' \
        "${s%:*}" "$(systemctl --user is-active "${s%:*}" || true)" "$(url "${s#*:}")" "${s#*:}"
    done ;;
  *) sed -n '2,6p' "$0" >&2; exit 1 ;;
esac
