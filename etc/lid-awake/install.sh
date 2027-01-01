#!/bin/sh
# Build lid-awake and install it as a root LaunchDaemon.
#   ./install.sh            build, install, (re)start
#   ./install.sh uninstall  stop, remove, restore disablesleep 0
#
# Registered networks (/usr/local/etc/lid-awake/networks) are kept by
# uninstall, since registering one again means going back to it.
#
# The binary is copied (not linked) to a root-owned path: a LaunchDaemon that
# runs a user-writable file would let any process of that user run code as root.
set -eu

label=local.lid-awake
bin=/usr/local/libexec/lid-awake
link=/usr/local/bin/lid-awake
plist=/Library/LaunchDaemons/$label.plist
here=$(cd "$(dirname "$0")" && pwd)

# bootout returns before the service is gone; bootstrapping again too early
# fails with "5: Input/output error", so wait until launchd forgets it.
stop() {
  sudo launchctl bootout system/$label 2>/dev/null || return 0
  i=0
  while launchctl print system/$label >/dev/null 2>&1; do
    i=$((i + 1))
    if [ "$i" -ge 50 ]; then
      echo "timed out waiting for $label to stop" >&2
      exit 1
    fi
    sleep 0.2
  done
}

case "${1:-install}" in
  install)
    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    swiftc -O -o "$tmp/lid-awake" "$here/lid-awake.swift"
    stop
    sudo install -d -o root -g wheel -m 755 /usr/local/libexec
    sudo install -o root -g wheel -m 755 "$tmp/lid-awake" "$bin"
    sudo install -d -o root -g wheel -m 755 /usr/local/bin
    sudo ln -sf "$bin" "$link"
    sudo install -o root -g wheel -m 644 "$here/$label.plist" "$plist"
    sudo launchctl bootstrap system "$plist"
    echo "installed; log: /var/log/lid-awake.log"
    echo "register a network: sudo lid-awake add NAME; check: lid-awake status"
    ;;
  uninstall)
    stop
    sudo rm -f "$plist" "$bin" "$link" /var/run/lid-awake.state
    sudo pmset -a disablesleep 0
    echo "uninstalled"
    ;;
  *)
    echo "usage: $0 [install|uninstall]" >&2
    exit 2
    ;;
esac
