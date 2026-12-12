"""Remove font entries pointing at deleted /nix/store paths from Wine prefixes.

Wine records host fonts (found through fontconfig) in the registry by their
absolute path, which on NixOS is a Z:\\nix\\store\\... path. After a nixpkgs
bump plus garbage collection those files are gone, and for every missing one
each Wine process scans all of /nix/store case-insensitively at startup. With
a few thousand stale entries the prefix takes minutes to start and explorer
times out ("nodrv_CreateWindow: The explorer process failed to start").

Usage: wine-prune-fonts [--dry-run] [--stop] [PREFIX...]

With no PREFIX, every prefix under ~/.wine, ~/Games and Steam's compatdata is
checked. A prefix whose wineserver is running is skipped (the server would
write its in-memory registry back over the edit) unless --stop is given,
which asks that wineserver to save and exit first; that ends the game.
"""

import argparse
import os
import re
import signal
import sys
import time

HOME = os.path.expanduser("~")
SEARCH_ROOTS = [
    # (root, how deep below it a prefix can be)
    (os.path.join(HOME, ".wine"), 0),
    (os.path.join(HOME, "Games"), 3),
    (os.path.join(HOME, ".local/share/Steam/steamapps/compatdata"), 2),
]
REG_FILES = ["system.reg", "user.reg", "userdef.reg"]
FONT_KEYS = {
    "software\\\\microsoft\\\\windows nt\\\\currentversion\\\\fonts",
    "software\\\\microsoft\\\\windows\\\\currentversion\\\\fonts",
    "software\\\\wine\\\\fonts\\\\external fonts",
}
STORE_VALUE = re.compile(r'^"[^"]*"="Z:\\\\nix\\\\store\\\\([^"]*)"$')


def find_prefixes():
    found = []
    for root, depth in SEARCH_ROOTS:
        if not os.path.isdir(root):
            continue
        base = root.rstrip("/").count("/")
        for dirpath, dirnames, filenames in os.walk(root):
            if "system.reg" in filenames:
                found.append(dirpath)
            if dirpath.count("/") - base >= depth:
                dirnames[:] = []
            else:
                # Lutris nests game prefixes inside a runner's prefix
                # (~/Games/gog/<game>), so keep walking past a prefix.
                dirnames[:] = [d for d in dirnames if d not in ("drive_c", "dosdevices")]
    return found


def server_dir_name(prefix):
    # Wine names the server dir after the prefix's device and inode.
    st = os.stat(prefix)
    return "server-%x-%x" % (st.st_dev, st.st_ino)


def running_wineservers():
    """Map server dir name -> wineserver pid, for this user's wineservers."""
    servers = {}
    uid = os.getuid()
    for pid in os.listdir("/proc"):
        if not pid.isdigit():
            continue
        try:
            if os.stat("/proc/" + pid).st_uid != uid:
                continue
            with open("/proc/%s/comm" % pid) as f:
                if f.read().strip() != "wineserver":
                    continue
            cwd = os.readlink("/proc/%s/cwd" % pid)
        except OSError:
            continue
        servers[os.path.basename(cwd.rstrip("/"))] = int(pid)
    return servers


def stop_wineserver(pid, timeout=30):
    # wineserver saves the registry before exiting on SIGTERM.
    try:
        os.kill(pid, signal.SIGTERM)
    except ProcessLookupError:
        return True
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if not os.path.exists("/proc/%d" % pid):
            return True
        time.sleep(0.2)
    return False


def stale_lines(path):
    """Return (lines, indexes of stale font values) for a .reg file."""
    with open(path, encoding="utf-8", errors="surrogateescape", newline="") as f:
        lines = f.readlines()
    stale = []
    in_font_key = False
    for i, line in enumerate(lines):
        if line.startswith("["):
            key = line[1:line.index("]")] if "]" in line else line[1:]
            in_font_key = key.lower() in FONT_KEYS
            continue
        if not in_font_key:
            continue
        m = STORE_VALUE.match(line.rstrip("\r\n"))
        if m and not os.path.exists("/nix/store/" + m.group(1).replace("\\\\", "/")):
            stale.append(i)
    return lines, stale


def prune_file(path, dry_run):
    lines, stale = stale_lines(path)
    if not stale or dry_run:
        return len(stale)
    drop = set(stale)
    backup = path + ".bak-stale-fonts"
    tmp = path + ".wine-prune-fonts.tmp"
    mode = os.stat(path).st_mode & 0o7777
    with open(backup, "w", encoding="utf-8", errors="surrogateescape", newline="") as f:
        f.writelines(lines)
    with open(tmp, "w", encoding="utf-8", errors="surrogateescape", newline="") as f:
        f.writelines(line for i, line in enumerate(lines) if i not in drop)
    os.chmod(tmp, mode)
    os.replace(tmp, path)
    return len(stale)


def main():
    p = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    p.add_argument("prefixes", nargs="*", metavar="PREFIX")
    p.add_argument("-n", "--dry-run", action="store_true", help="only report")
    p.add_argument("--stop", action="store_true",
                   help="stop a running prefix's wineserver (and its game) first")
    p.add_argument("-v", "--verbose", action="store_true", help="also list clean prefixes")
    args = p.parse_args()

    prefixes = args.prefixes or find_prefixes()
    servers = running_wineservers()
    skipped = 0
    seen = set()
    for prefix in prefixes:
        prefix = os.path.realpath(prefix)
        if prefix in seen:
            continue
        seen.add(prefix)
        regs = [os.path.join(prefix, r) for r in REG_FILES
                if os.path.isfile(os.path.join(prefix, r))]
        if not regs:
            print("%s: not a Wine prefix" % prefix, file=sys.stderr)
            continue
        counts = {r: len(stale_lines(r)[1]) for r in regs}
        total = sum(counts.values())
        if total == 0:
            if args.verbose:
                print("%s: clean" % prefix)
            continue

        pid = servers.get(server_dir_name(prefix))
        if pid and not args.dry_run:
            if not args.stop:
                print("%s: %d stale font entries, but its wineserver (pid %d) is running;"
                      " close the game or rerun with --stop" % (prefix, total, pid))
                skipped += 1
                continue
            print("%s: stopping wineserver (pid %d)" % (prefix, pid))
            if not stop_wineserver(pid):
                print("%s: wineserver did not exit; skipped" % prefix)
                skipped += 1
                continue

        verb = "would remove" if args.dry_run else "removed"
        for reg in regs:
            n = prune_file(reg, args.dry_run)
            if n:
                print("%s: %s %d stale font entries from %s"
                      % (prefix, verb, n, os.path.basename(reg)))
    return 1 if skipped else 0


if __name__ == "__main__":
    sys.exit(main())
