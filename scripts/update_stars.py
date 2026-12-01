import json
import os
import re
from http.client import HTTPException, HTTPSConnection
from pathlib import Path
from urllib.parse import parse_qs, urlsplit


YEAR = 2026
AOC_HOST = "adventofcode.com"
START = "<!-- aoc-stars:start -->"
END = "<!-- aoc-stars:end -->"


def fetch_stars(url: str, user_id: str, contact: str) -> dict[int, set[str]]:
    endpoint = urlsplit(url)
    if (
        endpoint.scheme != "https"
        or endpoint.netloc != AOC_HOST
        or not re.fullmatch(
            rf"/{YEAR}/leaderboard/private/view/[0-9]+\.json", endpoint.path
        )
        or not parse_qs(endpoint.query).get("view_key")
    ):
        raise SystemExit(
            "AOC_LEADERBOARD_URL must be the read-only JSON URL for the AoC 2026 leaderboard."
        )

    connection = HTTPSConnection(AOC_HOST, timeout=20)
    try:
        connection.request(
            "GET",
            f"{endpoint.path}?{endpoint.query}",
            headers={"User-Agent": f"aoc_2026 README star sync ({contact})"},
        )
        with connection.getresponse() as response:
            if response.status != 200:
                raise SystemExit(
                    f"AoC returned HTTP {response.status}. Check the JSON URL."
                )
            leaderboard = json.load(response)
    except (OSError, HTTPException, ValueError):
        raise SystemExit("Could not read the AoC leaderboard JSON.") from None
    finally:
        connection.close()

    try:
        members = leaderboard["members"]
        if user_id not in members:
            raise SystemExit("AOC_USER_ID was not found on the leaderboard.")
        progress = members[user_id]["completion_day_level"]
        return {int(day): set(parts.keys()) for day, parts in progress.items()}
    except (KeyError, TypeError, ValueError, AttributeError):
        raise SystemExit(
            "The AoC JSON does not contain progress in the expected format."
        ) from None


def render_table(root: Path, stars: dict[int, set[str]]) -> str:
    lines = [
        "| Day | R | Python | Part 1 | Part 2 |",
        "| --- | --- | --- | --- | --- |",
    ]
    solution_days = {
        int(folder.name)
        for folder in (root / "days").iterdir()
        if folder.is_dir() and re.fullmatch(r"[0-9]{2}", folder.name)
    }
    for day in sorted(solution_days | stars.keys()):
        day_link = f"[{day:02d}](https://{AOC_HOST}/{YEAR}/day/{day})"
        files = [
            ("R", f"days/{day:02d}/solution.R"),
            ("Python", f"days/{day:02d}/solution.py"),
        ]
        links = [
            f"[{label}]({path})" if (root / path).is_file() else "—"
            for label, path in files
        ]
        earned = stars.get(day, set())
        parts = ["⭐" if part in earned else "—" for part in ("1", "2")]
        lines.append("| " + " | ".join([day_link, *links, *parts]) + " |")
    return "\n".join(lines)


def update_readme(root: Path, stars: dict[int, set[str]]) -> bool:
    table = render_table(root, stars)
    updates = {}
    for name in ("README.qmd", "README.md"):
        readme = root / name
        original = readme.read_text(encoding="utf-8")
        before, _, content = original.partition(START)
        _, end, after = content.partition(END)
        if not end or original.count(START) != 1 or original.count(END) != 1:
            raise SystemExit(f"{name} must contain exactly one aoc-stars block.")

        updated = f"{before}{START}\n\n{table}\n\n{END}{after}"
        if updated != original:
            updates[readme] = updated

    for readme, updated in updates.items():
        readme.write_text(updated, encoding="utf-8")
    return bool(updates)


def main() -> None:
    url = os.environ.get("AOC_LEADERBOARD_URL", "").strip()
    user_id = os.environ.get("AOC_USER_ID", "").strip()
    contact = os.environ.get("AOC_CONTACT", "").strip()
    if not url or not contact or not re.fullmatch(r"[0-9]+", user_id):
        raise SystemExit(
            "Set AOC_LEADERBOARD_URL, AOC_CONTACT, and a numeric AOC_USER_ID."
        )

    root = Path(__file__).resolve().parents[1]
    changed = update_readme(root, fetch_stars(url, user_id, contact))
    if changed:
        print("README updated.")
    else:
        print("The README is already up to date.")


if __name__ == "__main__":
    main()
