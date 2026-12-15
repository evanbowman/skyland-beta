#!/usr/bin/env python3
"""Summarize offline VS match logs from the desktop build.

Each offline VS match on desktop writes ~/skyland_vs_logs/match_<date>.txt
(source/skyland/scene/offlineVsLog.cpp). Lines after the header are
"t <seconds> <event> ...", or "p <seconds> <event> ..." during prep, before the
opponent appears, timed from the start of prep:

  terrain <side> <size>              a side's terrain size, then its rooms
  rooms <side> (name x y)...         every room on that side
  built <side> <name> <x> <y>        a room appeared
  gone <side> <name> <x> <y> hp h/m  a room vanished (destroyed or salvaged),
                                     with its health a second before
  aim <side> <weapon> <x> <y> <tx> <ty> <target room>
  estimate player-kills-in <s> opponent-kills-in <s> coins <c>
  fight                              prep is over: the opponent appeared
  rewind                             the clock went back
  result win|loss                    from the player's side; absent if quit

usage: python3 tools/vs_log_report.py [log files or folders]
       (default: ~/skyland_vs_logs)
"""

import collections
import os
import sys


WEAPONS = {
    "annihilator", "arc-gun", "ballista", "beam-gun", "cannon", "clump-bomb",
    "decimator", "fire-charge", "flak-gun", "incinerator", "ion-cannon",
    "missile-silo", "nemesis", "particle-lance", "rocket-bomb", "sparker",
    "spark-cannon", "warhead",
}


def parse(path):
    m = {"path": path, "settings": {}, "result": None, "seconds": 0,
         "events": []}
    for raw in open(path):
        parts = raw.split()
        if not parts:
            continue
        if parts[0] == "settings":
            it = iter(parts[1:])
            m["settings"] = {k: v for k, v in zip(it, it)}
        elif parts[0] == "p":
            m["events"].append((0, parts[2], parts[3:]))
        elif parts[0] == "t":
            t = int(parts[1])
            m["seconds"] = max(m["seconds"], t)
            m["events"].append((t, parts[2], parts[3:]))
            if parts[2] == "result":
                m["result"] = parts[3]
    return m


def files(args):
    paths = []
    for a in args or [os.path.expanduser("~/skyland_vs_logs")]:
        if os.path.isdir(a):
            paths += [os.path.join(a, f) for f in sorted(os.listdir(a))
                      if f.endswith(".txt")]
        else:
            paths.append(a)
    return paths


def first(events, kind, side, pred=lambda a: True):
    for t, k, a in events:
        if k == kind and a and a[0] == side and pred(a):
            return t, a
    return None


def main():
    matches = [parse(p) for p in files(sys.argv[1:])]
    if not matches:
        print("no logs found")
        return

    print("%-26s %-6s %5s %6s %6s  %s" % (
        "match", "result", "secs", "diff%", "coins", "first opponent weapon lost"))
    for m in matches:
        s = m["settings"]
        lost = first(m["events"], "gone", "opponent", lambda a: a[1] in WEAPONS)
        print("%-26s %-6s %5d %6s %6s  %s" % (
            os.path.basename(m["path"])[:26], m["result"] or "quit",
            m["seconds"], s.get("difficulty", "?"), s.get("coins", "?"),
            "%ss, %s" % (lost[0], lost[1][1]) if lost else "-"))

    finished = [m for m in matches if m["result"]]
    wins = sum(m["result"] == "win" for m in finished)
    print("\n%d matches, %d finished, player won %d" % (
        len(matches), len(finished), wins))

    def tally(kind, side, field):
        c = collections.Counter()
        for m in matches:
            for t, k, a in m["events"]:
                if k == kind and a and a[0] == side:
                    c[a[field]] += 1
        return c

    def show(title, counter, n=10):
        total = sum(counter.values())
        if total:
            print("%s (%d): %s" % (title, total, ", ".join(
                "%s %d" % kv for kv in counter.most_common(n))))

    print()
    show("player built", tally("built", "player", 1))
    show("player lost", tally("gone", "player", 1))
    show("player aimed at", tally("aim", "player", 6))
    show("opponent built", tally("built", "opponent", 1))
    show("opponent lost", tally("gone", "opponent", 1))
    show("opponent aimed at", tally("aim", "opponent", 6))

    # How the estimate's verdict compared with the result, at a few points.
    print("\nestimate picked the winner, by share of match elapsed:")
    for lo, hi in ((0, .25), (.25, .5), (.5, .75), (.75, 1.01)):
        right = n = 0
        for m in finished:
            for t, k, a in m["events"]:
                if k != "estimate" or not m["seconds"]:
                    continue
                if not lo <= t / m["seconds"] < hi:
                    continue
                p, o = a[1], a[3]
                p = float("inf") if p == "never" else float(p)
                o = float("inf") if o == "never" else float(o)
                if p == o:
                    continue
                n += 1
                right += (p < o) == (m["result"] == "win")
        if n:
            print("  %3d-%3d%%: %d%% of %d samples" % (
                lo * 100, min(hi, 1) * 100, 100 * right // n, n))


if __name__ == "__main__":
    main()
