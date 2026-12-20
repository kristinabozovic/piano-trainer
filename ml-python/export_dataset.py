import json
import re
from pathlib import Path


def parse_edn_vector(line: str, key: str) -> list[float]:
    pattern = rf":{key}\s*[\[\(]([^\]\)]+)[\]\)]"
    match = re.search(pattern, line)
    if not match:
        return []
    tokens = match.group(1).strip().split()
    values: list[float] = []
    for tok in tokens:
        try:
            values.append(float(tok))
        except ValueError:
            continue
    return values


def parse_label(line: str) -> str | None:
    match = re.search(r":label\s+:([\w-]+)", line)
    return match.group(1) if match else None


def parse_timestamp(line: str) -> int | None:
    match = re.search(r":timestamp\s+(\d+)", line)
    return int(match.group(1)) if match else None


def load_edn_sessions(edn_path: Path) -> list[dict]:
    if not edn_path.exists():
        raise FileNotFoundError(f"File is not found: {edn_path}")

    sessions: list[dict] = []
    with edn_path.open("r", encoding="utf-8") as f:
        for idx, raw_line in enumerate(f, start=1):
            line = raw_line.strip()
            if not line:
                continue

            expected = parse_edn_vector(line, "expected")
            played = parse_edn_vector(line, "played")
            deviations = parse_edn_vector(line, "deviations")

            #If deviations hasn't been written/it's shorter, calculate abs err
            if not deviations and expected and played:
                n = min(len(expected), len(played))
                deviations = [abs(expected[i] - played[i]) for i in range(n)]

            sessions.append({
                "session_index": idx,
                "label": parse_label(line),
                "timestamp": parse_timestamp(line),
                "expected": expected,
                "played": played,
                "deviations": deviations,
            })
    return sessions


def inspect_sessions(sessions: list[dict]) -> None:
    print(f"Total loaded sessions: {len(sessions)}")
    if not sessions:
        return

    lengths = [len(s["deviations"]) for s in sessions]
    non_empty = [l for l in lengths if l > 0]
    print(f"Sessions with detected notes (>0): {len(non_empty)}/{len(sessions)}")
    if non_empty:
        print(f"Min length: {min(non_empty)}, Max length: {max(non_empty)}")

    for s in sessions:
        devs = s["deviations"]
        avg_dev = sum(devs) / len(devs) if devs else 0.0
        print(
            f"  #{s['session_index']:02d} | "
            f"label={s['label']}, "
            f"played={len(s['played']):2d}, expected={len(s['expected']):2d}, "
            f"avg_dev={avg_dev:.1f} ms"
        )


def main() -> None:
    base_dir = Path(__file__).resolve().parent
    edn_file = base_dir.parent / "dataset.edn"
    out_file = base_dir / "parsed_sessions.json"

    sessions = load_edn_sessions(edn_file)
    inspect_sessions(sessions)

    out_file.write_text(json.dumps(sessions, indent=2), encoding="utf-8")
    print(f"\nSaved in: {out_file}")


if __name__ == "__main__":
    main()

#python ml-python/export_dataset.py