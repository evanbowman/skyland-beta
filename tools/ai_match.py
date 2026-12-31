#!/usr/bin/env python3
"""Run AI-vs-AI matches with the desktop build, or watch one.

  ai_match.py run --seeds 1-100 [--set mirror=1] [--set ai-build=3]
  ai_match.py run --seeds 1-50 --castle castle_0.lisp
  ai_match.py watch 17 [--set ...] [--castle castle_0.lisp]

Both islands are procedurally generated (scripts/test/ai-match.lisp). A seed
always replays the same match, so a match from a batch can be watched.

--set name=value binds match-<name> to a lisp value before setup (true is 1,
false is nil; 0 is true). Settings: size, mirror, ai-build (0 off, 1 both,
2 opponent only, 3 player only), budget, attrition (percent of fire the
estimate assumes goes at weapons; 0 off), and focus (sides as for ai-build:
weapons fire together at the easiest enemy weapon or power room, as the offline
VS opponent does).

--castle plays a castle saved by offline VS (/vs/castle_<n>.lisp in the save
file; extract a GBA or desktop save with tools/unpack_sav.py) on the player's
side, against opponents generated as in offline VS, one per seed.
--set opponent-coins=<percent> gives the opponent that percent of the castle's
coins; by default it gets what it had in the castle's match.
"""

import argparse
import collections
import concurrent.futures
import csv
import os
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_BINARY = os.path.join(ROOT, "build-desktop", "Skyland.app",
                              "Contents", "MacOS", "Skyland")
DEFAULT_OUT = os.path.join(ROOT, "build-desktop", "ai-matches")
SIDES = ("player", "opponent")


def parse_seeds(spec):
    seeds = []
    for part in spec.split(","):
        if "-" in part:
            lo, hi = part.split("-")
            seeds.extend(range(int(lo), int(hi) + 1))
        else:
            seeds.append(int(part))
    return seeds


def match_eval(settings):
    forms = []
    for s in settings:
        name, value = s.split("=", 1)
        forms.append(f"(global 'match-{name}) (setq match-{name} {value})")
    return " ".join(forms)


def castle_setting(path):
    lines = []
    # Files from a GBA save can end in a null byte.
    with open(path, "rb") as f:
        text = f.read().replace(b"\0", b"").decode()
        for line in text.splitlines():
            line = line.split(";", 1)[0].strip()
            if line:
                lines.append(line)
    return "castle='" + " ".join(lines)


def describe_castle(path):
    text = castle_setting(path)
    rooms = text.count("(") - text.count(" . ") - 4
    fields = {}
    for name in ("result", "coins", "peak-value", "terrain"):
        marker = f"({name} . "
        if marker in text:
            fields[name] = text.split(marker, 1)[1].split(")", 1)[0]
    print(f"castle {path}: " + ", ".join(f"{k} {v}" for k, v in fields.items()))


def command(binary, seed, settings, watch=False):
    # After a crash, macOS asks whether to reopen the app's windows, and every
    # match then waits on that prompt.
    cmd = [binary, f"--ai-match={seed}", "-ApplePersistenceIgnoreState", "YES"]
    if settings:
        cmd.append(f"--match-eval={match_eval(settings)}")
    if watch:
        cmd.append("--watch")
    return cmd


def parse_log(text):
    r = {"winner": "crashed", "seconds": None, "actions": [], "start": None,
         "end_rooms": None, "error": None, "self_hits": None}
    for line in text.splitlines():
        if r["error"] is None and ("[ERR" in line or "fatal" in line):
            r["error"] = line.strip()
        f = line.strip().split(",")
        if f[0] == "ai-match-start":
            r["start"] = [int(x) for x in f[2:6]]
        elif f[0] == "ai-match-end":
            r["winner"] = f[2]
            r["seconds"] = int(f[3])
            r["end_rooms"] = [int(f[4]), int(f[5])]
            if len(f) >= 8:
                r["self_hits"] = [int(f[6]), int(f[7])]
        elif f[0] == "ai-build":
            r["actions"].append((int(f[1]), f[2], f[3], f[4]))
    return r


def run_one(binary, seed, settings, out_dir, timeout):
    work = os.path.join(out_dir, f"seed-{seed}")
    os.makedirs(work, exist_ok=True)
    try:
        # Keeps each match out of the Dock and from taking keyboard focus.
        env = dict(os.environ, SDL_MAC_BACKGROUND_APP="1")
        p = subprocess.run(command(binary, seed, settings), cwd=work, env=env,
                           capture_output=True, text=True, timeout=timeout)
        text = p.stdout + p.stderr
    except subprocess.TimeoutExpired as e:
        # Usually empty: the game's output is buffered until it exits.
        out = e.stdout or ""
        text = out.decode(errors="replace") if isinstance(out, bytes) else out
        text += "\nai_match.py: hung, killed\n"
    with open(os.path.join(work, "match.log"), "w") as f:
        f.write(text)
    r = parse_log(text)
    if "ai_match.py: hung" in text:
        r["winner"] = "hung"
    return seed, r


def summarize(results, out_dir):
    n = len(results)
    winners = collections.Counter(r["winner"] for r in results.values())
    print(f"\n{n} matches")
    for w in ("player", "opponent", "timeout", "draw", "crashed", "hung"):
        if winners[w]:
            print(f"  {w:9} {winners[w]:4}  ({100 * winners[w] / n:.0f}%)")

    failed = [(seed, r) for seed, r in sorted(results.items())
              if r["winner"] in ("crashed", "hung")]
    for seed, r in failed[:5]:
        print(f"    seed {seed} {r['winner']}: {r['error'] or 'no error logged'}")

    finished = [r["seconds"] for r in results.values()
                if r["winner"] in ("player", "opponent")]
    if finished:
        finished.sort()
        print(f"  battle length: median {finished[len(finished) // 2]}s, "
              f"range {finished[0]}-{finished[-1]}s")

    hits = [r["self_hits"] for r in results.values() if r["self_hits"]]
    if hits:
        print(f"  shots hitting their own island, per match: "
              f"player {sum(h[0] for h in hits) / len(hits):.1f}, "
              f"opponent {sum(h[1] for h in hits) / len(hits):.1f}")

    for side in SIDES:
        acts = [a for r in results.values() for a in r["actions"]
                if a[1] == side]
        if not acts:
            print(f"  {side}: no build actions")
            continue
        kinds = collections.Counter(a[2] for a in acts)
        rooms = collections.Counter(a[3] for a in acts if a[2] == "build")
        sold = collections.Counter(a[3] for a in acts if a[2] == "salvage")
        print(f"  {side}: {kinds['build'] / n:.1f} builds and "
              f"{kinds['salvage'] / n:.1f} sales per match")
        print(f"    builds: " + ", ".join(
            f"{k} {v}" for k, v in rooms.most_common(6)))
        if sold:
            print(f"    sells:  " + ", ".join(
                f"{k} {v}" for k, v in sold.most_common(6)))

    csv_path = os.path.join(out_dir, "results.csv")
    with open(csv_path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["seed", "winner", "seconds",
                    "player_rooms", "player_value",
                    "opponent_rooms", "opponent_value",
                    "player_rooms_end", "opponent_rooms_end",
                    "player_builds", "player_sales",
                    "opponent_builds", "opponent_sales",
                    "player_self_hits", "opponent_self_hits"])
        for seed in sorted(results):
            r = results[seed]
            start = r["start"] or [""] * 4
            end = r["end_rooms"] or ["", ""]
            counts = []
            for side in SIDES:
                for kind in ("build", "salvage"):
                    counts.append(sum(1 for a in r["actions"]
                                      if a[1] == side and a[2] == kind))
            w.writerow([seed, r["winner"], r["seconds"]] + start + end +
                       counts + (r["self_hits"] or ["", ""]))
    print(f"\nper-match results: {csv_path}")
    print(f"estimate accuracy: python3 tools/battle_estimate_report.py "
          f"{out_dir}/seed-*/match.log")


def main():
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--binary", default=DEFAULT_BINARY)
    common.add_argument("--set", action="append", default=[],
                        metavar="NAME=VALUE")
    common.add_argument("--castle", metavar="FILE",
                        help="a castle saved by offline VS")

    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawTextHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)

    run = sub.add_parser("run", parents=[common],
                         help="run a batch of headless matches")
    run.add_argument("--seeds", default="1-50")
    run.add_argument("--jobs", type=int,
                     default=max(1, (os.cpu_count() or 2) // 2))
    run.add_argument("--out", default=DEFAULT_OUT)
    run.add_argument("--timeout", type=int, default=120,
                     help="real seconds before a match counts as hung")

    watch = sub.add_parser("watch", parents=[common],
                           help="watch one match in a window")
    watch.add_argument("seed", type=int)

    args = ap.parse_args()

    if not os.path.exists(args.binary):
        sys.exit(f"no desktop build at {args.binary} (see --binary)")

    if args.castle:
        describe_castle(args.castle)
        args.set.append(castle_setting(args.castle))

    if args.cmd == "watch":
        work = os.path.join(DEFAULT_OUT, f"watch-{args.seed}")
        os.makedirs(work, exist_ok=True)
        sys.exit(subprocess.call(
            command(args.binary, args.seed, args.set, watch=True), cwd=work))

    seeds = parse_seeds(args.seeds)
    os.makedirs(args.out, exist_ok=True)
    results = {}
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        futures = [pool.submit(run_one, args.binary, s, args.set, args.out,
                               args.timeout) for s in seeds]
        for i, fut in enumerate(concurrent.futures.as_completed(futures), 1):
            seed, r = fut.result()
            results[seed] = r
            print(f"\r{i}/{len(seeds)} matches", end="", flush=True)
    summarize(results, args.out)


if __name__ == "__main__":
    main()
