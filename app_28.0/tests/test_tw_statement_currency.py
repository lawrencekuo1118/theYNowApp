"""`.TW`/`.TWO` statement currency must follow Yahoo's reporting currency.

A listing suffix is not the books. USD-reporting names must not be cached as TWD.
Unknown reporting currency may fall back to TWD only after Yahoo was consulted,
and that fallback is marked `financial_currency_source=suffix_fallback`.
"""
import sys
import types
from pathlib import Path

APP = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(APP))


def _ensure_module(name):
    if name in sys.modules:
        return sys.modules[name]
    try:
        return __import__(name)
    except ImportError:
        mod = types.ModuleType(name)
        sys.modules[name] = mod
        return mod


pd = _ensure_module("pandas")
_ensure_module("yfinance")
if not hasattr(pd, "DataFrame"):
    class _EmptyFrame:
        empty = True

        def __init__(self, *args, **kwargs):
            self.empty = True

    pd.DataFrame = _EmptyFrame
    pd.isna = lambda value: value is None
    pd.Timestamp = lambda *args, **kwargs: None

import deep_scraper as ds  # noqa: E402


class _Stock:
    def __init__(self, info, calls):
        self._info = info
        self._calls = calls
        empty = pd.DataFrame()
        for name in (
            "income_stmt",
            "financials",
            "incomestmt",
            "balance_sheet",
            "balancesheet",
            "cashflow",
            "cash_flow",
        ):
            setattr(self, name, empty)

    @property
    def info(self):
        self._calls.append("info")
        return self._info


def scrape(ticker, info, hints=None, **kwargs):
    calls = []
    ds._yahoo_gate_acquire = lambda *args, **kwargs: None
    ds._yf_ticker = lambda symbol: _Stock(info, calls)
    ds._RANKING_CCY_HINTS.clear()
    if hints is not None:
        ds._RANKING_CCY_HINTS[str(ticker).strip().upper()] = hints
    try:
        out = ds.scrape_all_financials_yf(ticker, **kwargs)
    finally:
        ds._RANKING_CCY_HINTS.clear()
    return out, calls


fails = []


def check(label, cond, detail=""):
    if cond:
        print("OK", label)
        return
    print("FAIL", label, detail)
    fails.append(label)


# Yahoo reports USD books on a TWD quote. Magnitudes must not be labeled TWD.
out, calls = scrape("4966.TWO", {"currency": "TWD", "financialCurrency": "USD"})
meta = out["_meta"]
check(
    "reported USD kept",
    meta.get("financialCurrency") == "USD" and meta.get("financial_currency") == "USD",
    "meta=%s calls=%s" % (meta, calls),
)
check("quote stays TWD", meta.get("currency") == "TWD", "meta=%s" % meta)
check("yahoo info was read", calls == ["info"], "calls=%s" % calls)
check(
    "reported source is yahoo",
    meta.get("financial_currency_source") == "yahoo",
    "source=%s" % meta.get("financial_currency_source"),
)

# v7 ranking quote often has currency and no financialCurrency.
out, calls = scrape(
    "4966.TWO",
    {"currency": "TWD", "financialCurrency": "usd"},
    hints=("TWD", None),
)
meta = out["_meta"]
check(
    "quote-only hint does not force TWD",
    meta.get("financialCurrency") == "USD",
    "meta=%s calls=%s" % (meta, calls),
)

# No reporting currency from Yahoo: TWD fallback, and it is labeled as such.
out, calls = scrape("2330.TW", {"currency": "TWD"})
meta = out["_meta"]
check(
    "unknown falls back to TWD",
    meta.get("financialCurrency") == "TWD",
    "meta=%s" % meta,
)
check(
    "fallback is documented",
    meta.get("financial_currency_source") == "suffix_fallback",
    "source=%s calls=%s" % (meta.get("financial_currency_source"), calls),
)
check("fallback still consulted yahoo", calls == ["info"], "calls=%s" % calls)

# An explicit reporting currency is the source of truth.
out, calls = scrape(
    "4966.TWO",
    {"financialCurrency": "TWD"},
    financial_currency="USD",
    quote_currency="TWD",
)
meta = out["_meta"]
check("argument USD kept", meta.get("financialCurrency") == "USD", "meta=%s" % meta)
check("known currencies skip info", calls == [], "calls=%s" % calls)
check(
    "argument source",
    meta.get("financial_currency_source") == "argument",
    "source=%s" % meta.get("financial_currency_source"),
)

# Ranking already learned USD books. Do not replace them with the suffix.
out, calls = scrape(
    "4966.TWO",
    {"financialCurrency": "TWD"},
    hints=("TWD", "USD"),
)
meta = out["_meta"]
check("ranking hint USD kept", meta.get("financialCurrency") == "USD", "meta=%s" % meta)
check("hint skips info", calls == [], "calls=%s" % calls)
check(
    "hint source",
    meta.get("financial_currency_source") == "ranking_hint",
    "source=%s" % meta.get("financial_currency_source"),
)

# Non-TW: missing financialCurrency stays empty. Do not copy the quote.
out, calls = scrape("TSM", {"currency": "USD"})
meta = out["_meta"]
check(
    "ADR financial currency stays empty",
    meta.get("financialCurrency") == "",
    "meta=%s" % meta,
)
check("ADR quote from yahoo", meta.get("currency") == "USD", "meta=%s" % meta)

if fails:
    print("FAIL", len(fails))
    raise SystemExit(1)
print("ALL PASS")
