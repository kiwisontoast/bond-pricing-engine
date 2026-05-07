"""
Reads bonds_priced.csv produced by the GnuCOBOL BOND-PRICER utility
and prints a portfolio summary. Designed for downstream consumption
(pandas, plotly, etc.)
"""

from __future__ import annotations

import csv
import sys
from decimal import Decimal, getcontext
from pathlib import Path

getcontext().prec = 28


def _to_decimal(s: str) -> Decimal:
    return Decimal(s.replace(",", "").strip() or "0")


def load_priced(path: Path) -> list[dict]:
    rows: list[dict] = []
    with path.open(newline="") as fh:
        reader = csv.DictReader(fh)
        for raw in reader:
            row = {
                k.strip(): (v or "").strip() for k, v in raw.items() if k is not None
            }
            rows.append(
                {
                    "bond_id": row["BOND_ID"],
                    "face_value": _to_decimal(row["FACE_VALUE"]),
                    "coupon_pct": _to_decimal(row["COUPON_PCT"]),
                    "ytm_pct": _to_decimal(row["YTM_PCT"]),
                    "years": _to_decimal(row["YEARS"]),
                    "freq": int(_to_decimal(row["FREQ"])),
                    "present_value": _to_decimal(row["PRESENT_VALUE"]),
                    "macaulay": _to_decimal(row["MACAULAY_DURATION"]),
                    "modified": _to_decimal(row["MODIFIED_DURATION"]),
                    "status": row["STATUS"],
                }
            )
    return rows


def summarize(rows: list[dict]) -> None:
    ok = [r for r in rows if r["status"].upper().startswith("OK")]
    bad = [r for r in rows if not r["status"].upper().startswith("OK")]

    portfolio_pv = sum((r["present_value"] for r in ok), Decimal(0))
    portfolio_face = sum((r["face_value"] for r in ok), Decimal(0))

    if portfolio_pv:
        weighted_dur = (
            sum(r["modified"] * r["present_value"] for r in ok) / portfolio_pv
        )
    else:
        weighted_dur = Decimal(0)

    print("=" * 60)
    print("  PORTFOLIO ANALYTICS")
    print("=" * 60)
    print(f"  Bonds priced (OK)       : {len(ok):>10,}")
    print(f"  Bonds with errors       : {len(bad):>10,}")
    print(f"  Total face value        : ${portfolio_face:>16,.2f}")
    print(f"  Total present value     : ${portfolio_pv:>16,.2f}")
    if portfolio_face:
        prem = (portfolio_pv - portfolio_face) / portfolio_face * 100
        print(f"  Premium / discount      :  {prem:>16.4f}%")
    print(f"  PV-weighted mod-duration:  {weighted_dur:>16.6f} yrs")
    print("=" * 60)

    if not ok:
        return

    by_dur = sorted(ok, key=lambda r: r["modified"], reverse=True)
    print("\n  Top 5 most rate-sensitive (highest modified duration):")
    for r in by_dur[:5]:
        print(
            f"    {r['bond_id']:<16}  "
            f"PV ${r['present_value']:>14,.2f}  "
            f"ModDur {r['modified']:>8.4f}"
        )

    if bad:
        print("\n  Errored / skipped rows:")
        for r in bad:
            print(f"    {r['bond_id']:<16}  status={r['status']}")


def main(argv: list[str]) -> int:
    path = Path(argv[1]) if len(argv) > 1 else Path("bonds_priced.csv")
    if not path.exists():
        print(f"ERROR: {path} not found. Run the COBOL bond pricer first.")
        return 1
    rows = load_priced(path)
    summarize(rows)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
