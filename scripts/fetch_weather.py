#!/usr/bin/env python
"""Fetch and normalise IMD weather data for one station.

Usage: python fetch_weather.py <station_id> <output.json>
"""
import json
import sys
from datetime import date, timedelta

import requests

URL = "https://city.imd.gov.in/responsive/api/fetchCity_static.php"
HEADERS = {
    "Referer": "https://city.imd.gov.in/responsive/",
    "User-Agent": (
        "Mozilla/5.0 (Windows NT 10.0; Win64; x64) "
        "AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"
    ),
}


def num(v):
    try:
        return float(v)
    except (TypeError, ValueError):
        return None


def split_field(v):
    if isinstance(v, list):
        return [(p.strip() if isinstance(p, str) else p) for p in v]
    return [p.strip() for p in v.split(",")] if v else []


def parse(payload):
    t, series = payload[0], payload[1]
    cols = {k: split_field(t.get(k)) for k in
            ("fmax", "fmin", "ffc", "fimg", "rh0830d", "rh1730d", "wText", "wColor", "wImg")}
    count = len(cols["fmax"])
    if len(cols["ffc"]) != count:
        cols["ffc"] = [t.get(f"forecast{i}") for i in range(count)]

    def at(key, i):
        return (cols[key][i] if cols[key][i] is not None else None) if i < len(cols[key]) else None

    start = date.fromisoformat(t["dat"])
    forecast = [{
        "date": (start + timedelta(days=i)).isoformat(),
        "max_c": num(at("fmax", i)),
        "min_c": num(at("fmin", i)),
        "text": at("ffc", i),
        "icon": f"https://city.imd.gov.in/img/{at('fimg', i)}.gif" if at("fimg", i) else None,
        "rh_0830": num(at("rh0830d", i)),
        "rh_1730": num(at("rh1730d", i)),
        "warning": at("wText", i),
        "warning_color": at("wColor", i),
    } for i in range(count)]

    chart = [{
        "date": d, "label": v["DATE"],
        "max": v.get("MAX"), "max_normal": v.get("MAX_N"), "max_forecast": v.get("F_MAX"),
        "min": v.get("MIN"), "min_normal": v.get("MIN_N"), "min_forecast": v.get("F_MIN"),
    } for d, v in sorted(series.items()) if v.get("DATE")]

    return {
        "station": {"id": t["station_id"], "name": t["station"],
                    "lat": num(t.get("lat")), "lon": num(t.get("lon"))},
        "date": t["dat"],
        "updated": t.get("updat"),
        "past_24h": {
            "max_c": num(t.get("max")), "max_departure": num(t.get("maxdep")),
            "min_c": num(t.get("min")), "min_departure": num(t.get("mindep")),
            "rainfall_mm": num(t.get("rainfall")),
            "rh_0830": num(t.get("rh0830")), "rh_1730": num(t.get("rh1730")),
        },
        "astro": {k: t.get(k) for k in ("sunrise", "sunset", "moonrise", "moonset")},
        "forecast": forecast,
        "chart": chart,
        "climate_url": t.get("extreme_url"),
    }


def main(station_id, out_path):
    try:
        r = requests.post(
            URL, files={"ID": (None, str(station_id))},
            headers=HEADERS, timeout=60,
        )
        r.raise_for_status()
        data = parse(r.json())
    except requests.exceptions.Timeout:
        print(f"WARNING: IMD timed out for {station_id} — keeping existing data", flush=True)
        sys.exit(0)
    except requests.exceptions.RequestException as e:
        print(f"WARNING: IMD fetch failed for {station_id}: {e} — keeping existing data", flush=True)
        sys.exit(0)
    with open(out_path, "w", encoding="utf-8") as f:
        json.dump(data, f, ensure_ascii=False, separators=(",", ":"))
    print(f"Written {out_path}  ({len(json.dumps(data))} bytes)")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
