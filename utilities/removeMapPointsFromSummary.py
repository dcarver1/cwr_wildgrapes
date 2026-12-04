#!/usr/bin/env python3
"""Take named points off the maps of a rendered per-taxon summary document.

Used for a taxon that keeps its published result but has mapped points the
ocean rule removes (adopted 4 Dec 2026; R2/dataProcessing/oceanFilter.R). Its
summary document is the published one and is not rendered again, so the points
are taken out of the document itself: every leaflet marker layer in the page
loses the markers that sit on a removed point. Nothing else in the page is
touched (tables, scores and rasters are the published ones).

  python3 utilities/removeMapPointsFromSummary.py <summary.html> <oceanRemoved.csv>

<oceanRemoved.csv> is the file applyOceanRule() / buildAggregateRun() writes
(columns longitudePoint, latitudePoint). The maps hold coordinates rounded to
three decimals, so a marker is matched within 0.0006 degrees (about 60 m). The
script stops without writing when the first map does not lose exactly as many
markers as the csv has rows; run again on an edited page it finds none and
says so.
"""
import csv
import json
import re
import sys

TOL = 6e-4


def main(html_path, csv_path):
    with open(csv_path, newline="", encoding="utf-8") as fh:
        removed = [(float(r["longitudePoint"]), float(r["latitudePoint"])) for r in csv.DictReader(fh)]
    if not removed:
        print("no points to remove")
        return
    with open(html_path, encoding="utf-8") as fh:
        page = fh.read()

    def near(lat, lng):
        return any(abs(lng - x) < TOL and abs(lat - y) < TOL for x, y in removed)

    pattern = re.compile(r'(<script type="application/json" data-for="htmlwidget-[^"]+">)(.*?)(</script>)', re.S)
    counts = []

    def edit(match):
        try:
            widget = json.loads(match.group(2))
        except ValueError:
            return match.group(0)
        calls = widget.get("x", {}).get("calls") if isinstance(widget.get("x"), dict) else None
        if not calls:
            return match.group(0)
        dropped_here = 0
        for call in calls:
            if call.get("method") not in ("addCircleMarkers", "addMarkers", "addCircles"):
                continue
            args = call["args"]
            lat, lng = args[0], args[1]
            if not isinstance(lat, list) or not isinstance(lng, list):
                continue
            n = len(lat)
            keep = [not near(la, lo) for la, lo in zip(lat, lng)]
            if all(keep):
                continue
            dropped_here += keep.count(False)

            def cut(value):
                if isinstance(value, list) and len(value) == n:
                    return [v for v, k in zip(value, keep) if k]
                if isinstance(value, dict):
                    return {key: cut(v) for key, v in value.items()}
                return value

            call["args"] = [cut(a) for a in args]
        if dropped_here == 0:
            return match.group(0)
        counts.append(dropped_here)
        text = json.dumps(widget, ensure_ascii=False, separators=(",", ":")).replace("</", "<\\/")
        return match.group(1) + text + match.group(3)

    edited = pattern.sub(edit, page)
    if not counts:
        print("no marker on a removed point (already edited?)")
        return
    if counts[0] != len(removed):
        sys.exit(f"first map would lose {counts[0]} markers, the csv lists {len(removed)}: nothing written")
    with open(html_path, "w", encoding="utf-8") as fh:
        fh.write(edited)
    print(f"{html_path}: markers removed per map {counts} for {len(removed)} points")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    main(sys.argv[1], sys.argv[2])
