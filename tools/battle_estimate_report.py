#!/usr/bin/env python3
#
# Checks battle-estimate predictions against real battle outcomes.
#
# Enable logging in game with (engine-set "battle_estimate_log" 1), play some
# battles on the desktop build, then run:
#
#   python3 tools/battle_estimate_report.py logfile.txt [more logs...]
#
# Each sample predicts that whichever island has the lower time-to-kill wins.
# Accuracy is broken down by how far into the battle the sample was taken.

import sys
from collections import defaultdict

MODES = ["adventure", "challenge", "tutorial", "sandbox", "multiplayer",
         "co_op", "skyland_forever", "macro"]

BUCKETS = [(0.0, 0.25), (0.25, 0.5), (0.5, 0.75), (0.75, 1.01)]


def mode_name(m):
    return MODES[m] if 0 <= m < len(MODES) else str(m)


def parse(paths):
    battles = []
    samples = []
    for path in paths:
        with open(path, errors="replace") as f:
            for line in f:
                line = line.strip()
                if line.startswith("battle-est-end,"):
                    _, mode, t, winner = line.split(",")
                    if samples:
                        battles.append({"mode": int(mode),
                                        "end": int(t),
                                        "winner": winner,
                                        "samples": samples})
                    samples = []
                elif line.startswith("battle-est,"):
                    _, mode, t, p, o = line.split(",")
                    t = int(t)
                    # Time went backwards: a rewind, or a new level after a
                    # battle that ended without a winner (e.g. surrender).
                    samples = [s for s in samples if s[0] < t]
                    samples.append((t, int(p), int(o)))
    return battles


def predict(p_ttk, o_ttk):
    if p_ttk < 0 and o_ttk < 0:
        return None
    if p_ttk < 0:
        return "opponent"
    if o_ttk < 0:
        return "player"
    if p_ttk == o_ttk:
        return None
    return "player" if p_ttk < o_ttk else "opponent"


def report(battles):
    if not battles:
        print("No finished battles found. Is battle_estimate_log enabled?")
        return

    winners = defaultdict(int)
    for b in battles:
        winners[b["winner"]] += 1
    majority = max(winners, key=winners.get)

    print(f"{len(battles)} finished battles "
          f"(player won {winners['player']}, opponent won {winners['opponent']})")
    modes = defaultdict(int)
    for b in battles:
        modes[mode_name(b["mode"])] += 1
    print("modes: " + ", ".join(f"{m} {n}" for m, n in sorted(modes.items())))
    print()

    print(f"{'battle elapsed':<16}{'estimate':>12}{'always ' + majority:>22}")
    for lo, hi in BUCKETS:
        right = total = base = 0
        for b in battles:
            for t, p, o in b["samples"]:
                frac = t / b["end"] if b["end"] else 0
                if not (lo <= frac < hi):
                    continue
                guess = predict(p, o)
                if guess is None:
                    continue
                total += 1
                right += guess == b["winner"]
                base += majority == b["winner"]
        label = f"{int(lo * 100)}-{min(int(hi * 100), 100)}%"
        if total:
            print(f"{label:<16}{right / total:>11.0%} {base / total:>21.0%}"
                  f"   ({total} samples)")
        else:
            print(f"{label:<16}{'-':>12}{'-':>22}")

    print()
    print("Misses at the last sample before the end:")
    misses = 0
    for i, b in enumerate(battles):
        t, p, o = b["samples"][-1]
        guess = predict(p, o)
        if guess is not None and guess != b["winner"]:
            misses += 1
            print(f"  battle {i + 1} ({mode_name(b['mode'])}): at {t}s of "
                  f"{b['end']}s, player ttk {p}, opponent ttk {o}, "
                  f"{b['winner']} won")
    if not misses:
        print("  none")


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print(__doc__ or "usage: battle_estimate_report.py LOGFILE...")
        sys.exit(1)
    report(parse(sys.argv[1:]))
