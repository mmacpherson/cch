#!/usr/bin/env python3
"""Read-only descriptive gap audit; writes aggregate JSON only to stdout.

python3 bench/usage_coverage_audit.py ~/.local/share/cch/events.db > /tmp/coverage.json
No forecast scores are produced. Each cell uses its own last 42 days, not
an assertion that every provider is currently collecting. Initial-window
totals are excluded, so this does not audit nominal window-start validity.
"""

import argparse
import datetime as dt
import json
import pathlib
import sqlite3
import zoneinfo


def audit(path, zone, days):
    connection = sqlite3.connect(
        pathlib.Path(path).resolve().as_uri() + "?mode=ro", uri=True
    )
    connection.execute("PRAGMA query_only=ON")
    connection.execute(
        "BEGIN"
    )  # One read snapshot across all cells while collectors keep running.
    result = []
    for agent in ["claude-code", "codex", "agy"]:
        for window, cluster in [("seven_day", 300), ("five_hour", 120)]:
            span = 7 * 86400 if window == "seven_day" else 5 * 3600
            rows = connection.execute(
                "SELECT observed_at/1000,used_percentage,resets_at FROM usage_observations "
                "WHERE agent=? AND window_key=? ORDER BY observed_at,id",
                (agent, window),
            ).fetchall()
            if not rows:
                continue
            canonical = {}
            previous = first_reset = None
            for reset in sorted({row[2] for row in rows}):
                if previous is None or reset - previous > cluster:
                    first_reset = reset
                canonical[reset] = first_reset
                previous = reset
            cutoff = max(ts for ts, _, _ in rows) - days * 86400

            def block(ts, window=window):
                if window == "five_hour":
                    return int(ts // 3600)
                return (
                    dt.datetime.fromtimestamp(ts, zone) - dt.timedelta(hours=4)
                ).date()

            stats = {
                "agent": agent,
                "window": window,
                "days_relative_to_last_reading": days,
                "intervals": 0,
                "positive_intervals": 0,
                "positive_gaps_over_hour": 0,
                "positive_block_crossings": 0,
                "censored_intervals": 0,
                "fractional_intervals": 0,
                "total_known_increment": 0.0,
                "increment_across_over_hour_gap": 0.0,
                "increment_across_block_boundary": 0.0,
            }
            last = {}
            for ts, pct, reset in rows:
                reset = canonical[reset]
                if ts < reset - span or ts >= reset:
                    continue
                previous = last.get(reset)
                if previous and pct < previous[1]:
                    continue
                if previous and previous[1] < 100 and ts > previous[0] and ts >= cutoff:
                    delta = pct - previous[1]
                    stats["intervals"] += 1
                    stats["censored_intervals"] += int(pct >= 100)
                    stats["fractional_intervals"] += int(delta != round(delta))
                    if delta > 0:
                        stats["positive_intervals"] += 1
                        stats["total_known_increment"] += delta
                        if ts - previous[0] > 3600:
                            stats["positive_gaps_over_hour"] += 1
                            stats["increment_across_over_hour_gap"] += delta
                        if block(previous[0]) != block(ts - 1e-6):
                            stats["positive_block_crossings"] += 1
                            stats["increment_across_block_boundary"] += delta
                last[reset] = ts, pct
            result.append(
                {
                    k: round(v, 6) if isinstance(v, float) else v
                    for k, v in stats.items()
                }
            )
    connection.close()
    return result


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("database")
    parser.add_argument("--zone", default="America/Los_Angeles")
    parser.add_argument("--days", type=int, default=42)
    args = parser.parse_args()
    print(
        json.dumps(
            audit(args.database, zoneinfo.ZoneInfo(args.zone), args.days), indent=2
        )
    )
