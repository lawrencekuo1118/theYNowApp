"""Missing 營業外收支 must not be stored as pretax = operating income.

Pretax is operating + non-operating only when both numbers were published.
A blank non-operating cell stays a blank Pretax Income cell.
"""
import sys
import types
from pathlib import Path

APP = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(APP))

try:
    import requests  # noqa: F401
except ImportError:
    sys.modules["requests"] = types.ModuleType("requests")

from tpex_financial_summary import rows_to_yahoo_shaped_statements  # noqa: E402


def _row(**overrides):
    base = {
        "period": "09/30/2025",
        "year": 2025,
        "quarter": 3,
        "revenue": 200.0,
        "op_income": 100.0,
        "nonop": None,
        "ni": 80.0,
        "eps": 1.2,
        "capital_stock_k": 1000.0,
        "bvps": 15.0,
        "equity_to_assets_pct": 50.0,
    }
    base.update(overrides)
    return base


def _line(stmts, label):
    rows = stmts["Income Statement"]["expanded"]["data"]
    return next(row for row in rows if row[0] == label)


def test_missing_nonop_leaves_pretax_blank():
    stmts = rows_to_yahoo_shaped_statements({"ok": True, "rows": [_row()]})
    assert _line(stmts, "Operating Income")[1] == "100000"
    assert _line(stmts, "Non Operating Income")[1] == ""
    assert _line(stmts, "Pretax Income")[1] == ""


def test_published_zero_nonop_keeps_pretax():
    stmts = rows_to_yahoo_shaped_statements({"ok": True, "rows": [_row(nonop=0.0)]})
    assert _line(stmts, "Non Operating Income")[1] == "0"
    assert _line(stmts, "Pretax Income")[1] == "100000"


def test_both_published_sum_to_pretax():
    stmts = rows_to_yahoo_shaped_statements({"ok": True, "rows": [_row(nonop=25.0)]})
    assert _line(stmts, "Pretax Income")[1] == "125000"


if __name__ == "__main__":
    test_missing_nonop_leaves_pretax_blank()
    test_published_zero_nonop_keeps_pretax()
    test_both_published_sum_to_pretax()
    print("PASS: missing non-operating income does not invent pretax")
