#!/usr/bin/env python3
"""Print every completed response, preserving zero and unknown as different values."""
import argparse
import json
from pathlib import Path


def summarize(path):
    records = [json.loads(line) for line in path.read_text().splitlines() if line.strip()]
    responses = [r for r in records if r["event"] == "finished" and r.get("response_id")]
    previous = {}
    seen = set()
    zeros = regressions = continuations = broken = routing_errors = total_zeros = 0
    tokens = {}
    print("request  input   cached  mode         continuity  routing-cookie names")
    for r in responses:
        if r["response_id"] in seen:
            raise ValueError("Duplicate response ID in metrics")
        seen.add(r["response_id"])
        usage = r.get("usage") or {}
        cached = (usage.get("input_tokens_details") or {}).get("cached_tokens")
        older = previous.get(r["turn"])
        total_zeros += cached == 0
        if r["turn"] in previous:
            continuations += 1
            zeros += cached == 0
            regressions += cached is not None and older is not None and cached < older
        if r["mode"] in ("turn-state", "codex"):
            routing_errors += r["turn_state_sent"] != tokens.get(r["turn"])
            if r.get("turn_state_received") and r["turn"] not in tokens:
                tokens[r["turn"]] = r["turn_state_received"]
        if r["previous_input_preserved"] is False or r["previous_response_replayed"] is False:
            broken += 1
        continuity = ("first" if r["previous_input_preserved"] is None else
                      "ok" if r["previous_input_preserved"] and r["previous_response_replayed"] else "CHANGED")
        print(f'{r["request"]:7}  {str(usage.get("input_tokens", "?")):>5}  '
              f'{str(cached) if cached is not None else "?":>7}  {r["mode"]:12} '
              f'{continuity:10}  {", ".join(r["cookie_names_sent"]) or "-"}')
        previous[r["turn"]] = cached
    print(f"{len(responses)} completed; {total_zeros} numeric zeros; {continuations} continuations; "
          f"{zeros} continuation zeros; {regressions} regressions; {broken} changed histories; "
          f"{routing_errors} turn-state replay mismatches")
    errors = [r for r in records if r["event"] in ("transport_error", "http_error", "cancelled")]
    print(f"{len(errors)} errors/cancellations; metrics: {path}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("metrics", type=Path, help="metrics.jsonl or its directory")
    args = parser.parse_args()
    summarize(args.metrics / "metrics.jsonl" if args.metrics.is_dir() else args.metrics)
