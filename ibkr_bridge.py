#!/usr/bin/env python3
"""
Interactive Brokers (IBKR) Automated Trading Bridge for Core-Satellite Model
=============================================================================
Provides end-to-end integration with Interactive Brokers TWS / IB Gateway
via `ib_async` (with `ib_insync` fallback) for `core_satellite_signal.R`:
  1. TWS / IB Gateway Connectivity Health Check (`check`)
  2. Real Account Balances & Position Synchronization (`sync` -> ibkr_state.json)
  3. Live Positions & Order History Inspection (`positions`, `orders`)
  4. Real-Time Market Data / Quotes Ingestion (`quotes` -> ibkr_quotes.json)
     using IBKR snapshots with high-speed concurrent Yahoo Finance fallback
  5. Machine-Readable Order Execution (`execute` on orders.json) with:
       - Emergency kill-switch verification (`STOP`, `HALT`, `EMERGENCY_STOP`)
       - 100% Stock Model Core ETF buy guard (`QLD`, `QQQ`, `TQQQ`)
       - Whole-share enforcement & per-order dollar safety ceiling
       - Sell-first sequencing with automatic cancellation of conflicting open
         GTC stop orders before selling
       - Atomic parent Market BUY + child GTC disaster STOP bracket orders

Default connection targets TWS Paper (`127.0.0.1:7497`) for safety.
Common IBKR ports:
  - 7497: TWS Paper Trading
  - 7496: TWS Live Trading
  - 4002: IB Gateway Paper Trading
  - 4001: IB Gateway Live Trading

Usage:
  python3 ibkr_bridge.py check --port=7497
  python3 ibkr_bridge.py sync --out=ibkr_state.json --dry_run=true
  python3 ibkr_bridge.py quotes --symbols_file=symbols_broad.txt --out=ibkr_quotes.json
  python3 ibkr_bridge.py execute --orders=orders.json --dry_run=true
  python3 ibkr_bridge.py positions --port=7497
  python3 ibkr_bridge.py orders --port=7497
"""

import os
import sys
import json
import time
import math
import argparse
import datetime
import urllib.request
from typing import List, Dict, Any, Optional, Tuple

ENV_FILE = ".env"
DEFAULT_STATE_FILE = "ibkr_state.json"
DEFAULT_QUOTES_FILE = "ibkr_quotes.json"
KILL_SWITCH_FILES = ["STOP", "HALT", "EMERGENCY_STOP"]
PROHIBITED_CORE_ETFS = {"QLD", "QQQ", "TQQQ"}
ACTIVE_ORDER_STATUSES = {
    "PendingSubmit",
    "PendingCancel",
    "PreSubmitted",
    "Submitted",
    "ApiPending",
}
PAPER_PORTS = {7497, 4002}
LIVE_PORTS = {7496, 4001}


def load_env(env_path: str = ENV_FILE) -> None:
    """Loads environment variables from .env file if present."""
    if os.path.exists(env_path):
        with open(env_path, "r") as f:
            for line in f:
                line = line.strip()
                if not line or line.startswith("#") or "=" not in line:
                    continue
                k, v = line.split("=", 1)
                k = k.strip().replace("export ", "")
                v = v.strip().strip("\"'")
                if k not in os.environ:
                    os.environ[k] = v


load_env()


# ==============================================================================
# Pure Helpers (Unit-Testable Without Live TWS / IB Gateway)
# ==============================================================================
def to_ibkr_symbol(symbol: str) -> str:
    """Normalizes Yahoo/R ticker syntax (e.g. BRK-B, BRK.B) to IBKR stock symbol ('BRK B')."""
    return symbol.strip().upper().replace("-", " ").replace(".", " ")


def from_ibkr_symbol(symbol: str) -> str:
    """Normalizes IBKR stock symbol (e.g. 'BRK B') back to canonical ticker ('BRK-B')."""
    return "-".join(symbol.strip().upper().split())


def describe_port_mode(port: int) -> str:
    if port in PAPER_PORTS:
        return "PAPER"
    if port in LIVE_PORTS:
        return "LIVE"
    return "CUSTOM"


def check_kill_switch(kill_files: Optional[List[str]] = None, base_dir: str = ".") -> Optional[str]:
    """Returns the first kill-switch filename found in base_dir, or None."""
    for kf in (kill_files or KILL_SWITCH_FILES):
        if os.path.exists(os.path.join(base_dir, kf)):
            return kf
    return None


def resolve_account(managed_accounts: List[str], requested_account: str = "") -> str:
    """Selects the target IBKR account from managed accounts."""
    cleaned = [a.strip() for a in (managed_accounts or []) if a and a.strip()]
    req = (requested_account or "").strip()
    if req:
        if cleaned and req not in cleaned:
            raise ValueError(
                f"Requested IBKR account '{req}' not in managed accounts: {', '.join(cleaned)}"
            )
        return req
    return cleaned[0] if cleaned else ""


def _safe_float(val: Any, default: float = 0.0) -> float:
    try:
        f = float(val)
        if math.isnan(f) or math.isinf(f):
            return default
        return f
    except (TypeError, ValueError):
        return default


def extract_account_summary_metrics(summary_items: List[Any], account: str = "") -> Dict[str, float]:
    """Extracts key USD/base-currency account metrics from ib.accountSummary() items."""
    wanted = {"NetLiquidation", "TotalCashValue", "AvailableFunds", "BuyingPower", "ExcessLiquidity"}
    selected: Dict[str, Tuple[int, float]] = {}

    for item in summary_items or []:
        tag = getattr(item, "tag", None)
        if tag not in wanted:
            continue
        item_acct = (getattr(item, "account", "") or "").strip()
        if account and item_acct and item_acct != account:
            continue
        currency = (getattr(item, "currency", "") or "").upper()
        # Priority: USD (2) > BASE (1) > other (0)
        prio = 2 if currency == "USD" else (1 if currency == "BASE" else 0)
        val = _safe_float(getattr(item, "value", None), default=math.nan)
        if math.isnan(val):
            continue
        prev = selected.get(tag)
        if prev is None or prio > prev[0]:
            selected[tag] = (prio, val)

    return {k: v[1] for k, v in selected.items()}


def extract_ibkr_positions(
    portfolio_items: List[Any],
    positions_items: Optional[List[Any]] = None,
    account: str = "",
) -> List[Dict[str, Any]]:
    """Builds normalized position dicts matching core_satellite_signal.R schema."""
    clean_positions: List[Dict[str, Any]] = []

    if portfolio_items:
        for item in portfolio_items:
            item_acct = (getattr(item, "account", "") or "").strip()
            if account and item_acct and item_acct != account:
                continue
            contract = getattr(item, "contract", None)
            sec_type = (getattr(contract, "secType", "STK") or "STK").upper()
            if sec_type not in ("STK", ""):
                continue
            raw_sym = getattr(contract, "symbol", "") or ""
            sym = from_ibkr_symbol(raw_sym)
            qty = _safe_float(getattr(item, "position", 0.0))
            if qty <= 0 or not sym:
                continue
            avg_cost = _safe_float(getattr(item, "averageCost", 0.0))
            mkt_px = _safe_float(getattr(item, "marketPrice", 0.0))
            mkt_val = _safe_float(getattr(item, "marketValue", 0.0))
            if mkt_val <= 0 and mkt_px > 0:
                mkt_val = qty * mkt_px
            elif mkt_val <= 0 and avg_cost > 0:
                mkt_val = qty * avg_cost
            if mkt_px <= 0 and qty > 0:
                mkt_px = mkt_val / qty
            cost_basis = qty * avg_cost
            unrealized_pnl = _safe_float(
                getattr(item, "unrealizedPNL", None),
                default=(mkt_val - cost_basis),
            )
            unrealized_pnl_pct = ((mkt_val / cost_basis) - 1.0) * 100.0 if cost_basis > 0 else 0.0
            clean_positions.append({
                "symbol": sym,
                "shares": round(qty, 6),
                "average_price": round(avg_cost, 4),
                "current_price": round(mkt_px, 4),
                "market_value": round(mkt_val, 2),
                "unrealized_pnl": round(unrealized_pnl, 2),
                "unrealized_pnl_pct": round(unrealized_pnl_pct, 2),
            })
        return clean_positions

    for p in positions_items or []:
        item_acct = (getattr(p, "account", "") or "").strip()
        if account and item_acct and item_acct != account:
            continue
        contract = getattr(p, "contract", None)
        sec_type = (getattr(contract, "secType", "STK") or "STK").upper()
        if sec_type not in ("STK", ""):
            continue
        raw_sym = getattr(contract, "symbol", "") or ""
        sym = from_ibkr_symbol(raw_sym)
        qty = _safe_float(getattr(p, "position", 0.0))
        if qty <= 0 or not sym:
            continue
        avg_cost = _safe_float(getattr(p, "avgCost", 0.0))
        mkt_val = qty * avg_cost
        clean_positions.append({
            "symbol": sym,
            "shares": round(qty, 6),
            "average_price": round(avg_cost, 4),
            "current_price": round(avg_cost, 4),
            "market_value": round(mkt_val, 2),
            "unrealized_pnl": 0.0,
            "unrealized_pnl_pct": 0.0,
        })
    return clean_positions


def build_account_state(
    account_number: str,
    total_equity: float,
    cash_avail: float,
    positions: List[Dict[str, Any]],
    is_simulation: bool = False,
    port: Optional[int] = None,
) -> Dict[str, Any]:
    """Constructs the broker state JSON payload consumed by core_satellite_signal.R."""
    total_positions_mv = round(sum(_safe_float(p.get("market_value", 0.0)) for p in positions), 2)
    signed_cash = round(total_equity - total_positions_mv, 2)
    margin_debt = round(max(0.0, total_positions_mv - total_equity), 2)
    state: Dict[str, Any] = {
        "broker": "ibkr",
        "account_number": account_number,
        "total_capital": round(total_equity, 2),
        "liquidation_value": round(total_equity, 2),
        "cash_balance": signed_cash,
        "margin_debt": margin_debt,
        "cash_available_for_trading": round(cash_avail, 2),
        "positions_market_value": total_positions_mv,
        "sync_time": datetime.datetime.now().isoformat(),
        "positions": positions,
        "is_simulation": is_simulation,
    }
    if port is not None:
        state["ibkr_port"] = port
        state["ibkr_mode"] = describe_port_mode(port)
    return state


def build_simulated_state_from_portfolio(
    portfolio_path: str = "portfolio_coresat.json",
    port: Optional[int] = None,
) -> Dict[str, Any]:
    """Generates a dry-run / fallback broker state from local portfolio_coresat.json."""
    sim_capital = 8000.0
    sim_cash = 8000.0
    sim_positions: List[Dict[str, Any]] = []

    if os.path.exists(portfolio_path):
        try:
            with open(portfolio_path, "r") as pf:
                pj = json.load(pf)
            sim_capital = float(pj.get("total_capital", 8000.0))
            sim_cash = float(pj.get("cash_balance", 0.0))

            cp = pj.get("core_position")
            if cp and isinstance(cp, dict) and cp.get("symbol") not in (None, "", "NONE") and float(cp.get("shares", 0)) > 0:
                shs = float(cp.get("shares", 0))
                px = float(cp.get("entry_price", 82.59))
                sim_positions.append({
                    "symbol": str(cp.get("symbol")).upper(),
                    "shares": shs,
                    "average_price": px,
                    "market_value": round(shs * px, 2),
                })

            dp = pj.get("defensive_position")
            if dp and isinstance(dp, dict) and dp.get("symbol") not in (None, "", "NONE") and float(dp.get("shares", 0)) > 0:
                shs = float(dp.get("shares", 0))
                px = float(dp.get("entry_price", 355.78))
                sim_positions.append({
                    "symbol": str(dp.get("symbol", "GLD")).upper(),
                    "shares": shs,
                    "average_price": px,
                    "market_value": round(shs * px, 2),
                })

            for sp in pj.get("satellite_positions", []):
                if float(sp.get("shares", 0)) > 0:
                    shs = float(sp.get("shares", 0))
                    px = float(sp.get("entry_price", 100.0))
                    sim_positions.append({
                        "symbol": str(sp.get("symbol")).upper(),
                        "shares": shs,
                        "average_price": px,
                        "market_value": round(shs * px, 2),
                    })
        except Exception:
            pass

    total_mv = round(sum(p["market_value"] for p in sim_positions), 2)
    state: Dict[str, Any] = {
        "broker": "ibkr",
        "account_number": "SIM_IBKR_ACCT",
        "total_capital": round(sim_capital, 2),
        "liquidation_value": round(sim_capital, 2),
        "cash_balance": round(sim_cash, 2),
        "margin_debt": round(max(0.0, total_mv - sim_capital), 2),
        "cash_available_for_trading": round(max(0.0, sim_cash), 2),
        "positions_market_value": total_mv,
        "sync_time": datetime.datetime.now().isoformat(),
        "positions": sim_positions,
        "is_simulation": True,
    }
    if port is not None:
        state["ibkr_port"] = port
        state["ibkr_mode"] = describe_port_mode(port)
    return state


def build_ibkr_order_spec(
    symbol: str,
    side: str,
    qty: int,
    stop_loss_price: Optional[float] = None,
    estimated_price: float = 0.0,
    estimated_outlay: float = 0.0,
    reason: str = "",
) -> Dict[str, Any]:
    """Builds a structured IBKR execution specification for a single SELL or BUY (+ optional GTC STOP)."""
    ibkr_sym = to_ibkr_symbol(symbol)
    side_u = side.strip().upper()
    spec: Dict[str, Any] = {
        "symbol": symbol.strip().upper(),
        "ibkr_symbol": ibkr_sym,
        "exchange": "SMART",
        "currency": "USD",
        "side": side_u,
        "quantity": int(qty),
        "estimated_price": round(float(estimated_price), 2),
        "estimated_outlay": round(float(estimated_outlay), 2),
        "reason": reason,
        "parent_order": {
            "action": side_u,
            "orderType": "MKT",
            "totalQuantity": int(qty),
            "tif": "DAY",
            "transmit": True,
        },
        "child_stop_order": None,
        "warnings": [],
    }

    if side_u == "BUY" and stop_loss_price is not None and isinstance(stop_loss_price, (int, float)):
        stop_val = round(float(stop_loss_price), 2)
        if stop_val > 0:
            if estimated_price > 0 and stop_val >= estimated_price:
                spec["warnings"].append(
                    f"Stop price ${stop_val:.2f} >= estimated entry ${estimated_price:.2f}"
                )
            spec["parent_order"]["transmit"] = False
            spec["child_stop_order"] = {
                "action": "SELL",
                "orderType": "STP",
                "auxPrice": stop_val,
                "totalQuantity": int(qty),
                "tif": "GTC",
                "transmit": True,
            }

    return spec


def prepare_execution_plan(
    orders: List[Dict[str, Any]],
    max_order_usd: float = 5000.0,
) -> Dict[str, Any]:
    """
    Validates, filters, and sequences orders.json into an executable IBKR plan:
      - SELLs run before BUYs (to release margin/cash and clear stops)
      - Core ETF BUYs (QLD, QQQ, TQQQ) are blocked (100% Stock Model guard)
      - Orders with < 1 whole share are skipped
      - BUY orders exceeding max_order_usd are skipped
    """
    sells_plan: List[Dict[str, Any]] = []
    buys_plan: List[Dict[str, Any]] = []
    blocked: List[Dict[str, Any]] = []
    skipped: List[Dict[str, Any]] = []

    raw_sells = [o for o in (orders or []) if str(o.get("side", "")).upper() == "SELL"]
    raw_buys = [o for o in (orders or []) if str(o.get("side", "")).upper() == "BUY"]

    for s in raw_sells:
        sym = str(s.get("symbol", "")).strip().upper()
        qty = int(s.get("shares_whole", math.floor(_safe_float(s.get("shares", 0.0)))))
        est_px = _safe_float(s.get("estimated_price", 0.0))
        outlay = _safe_float(s.get("estimated_outlay", qty * est_px))
        reason = str(s.get("reason", ""))
        if not sym or qty < 1:
            skipped.append({
                "symbol": sym,
                "side": "SELL",
                "reason": f"0 whole shares to sell (target={s.get('shares', 0)})",
            })
            continue
        sells_plan.append(
            build_ibkr_order_spec(
                symbol=sym,
                side="SELL",
                qty=qty,
                stop_loss_price=None,
                estimated_price=est_px,
                estimated_outlay=outlay,
                reason=reason,
            )
        )

    for b in raw_buys:
        sym = str(b.get("symbol", "")).strip().upper()
        if sym in PROHIBITED_CORE_ETFS:
            blocked.append({
                "symbol": sym,
                "side": "BUY",
                "reason": "Prohibited Core ETF: 100% Stock Model forbids Core ETF purchases.",
            })
            continue
        qty = int(b.get("shares_whole", math.floor(_safe_float(b.get("shares", 0.0)))))
        est_px = _safe_float(b.get("estimated_price", 0.0))
        outlay = _safe_float(b.get("estimated_outlay", qty * est_px))
        reason = str(b.get("reason", ""))
        if not sym or qty < 1:
            skipped.append({
                "symbol": sym,
                "side": "BUY",
                "reason": f"Allocation equates to {b.get('shares', 0)} shares (< 1 whole share).",
            })
            continue
        if max_order_usd > 0 and outlay > max_order_usd:
            skipped.append({
                "symbol": sym,
                "side": "BUY",
                "reason": f"Order outlay (${outlay:.2f}) exceeds max_order_usd ceiling (${max_order_usd:.2f}).",
            })
            continue
        buys_plan.append(
            build_ibkr_order_spec(
                symbol=sym,
                side="BUY",
                qty=qty,
                stop_loss_price=b.get("stop_loss_price"),
                estimated_price=est_px,
                estimated_outlay=outlay,
                reason=reason,
            )
        )

    return {
        "sells": sells_plan,
        "buys": buys_plan,
        "blocked": blocked,
        "skipped": skipped,
    }


def load_symbols_from_file(symbols_file: str) -> List[str]:
    """Reads universe symbols plus mandatory benchmark/defensive tickers."""
    symbols = ["QQQ", "GLD", "SGOV"]
    if os.path.exists(symbols_file):
        with open(symbols_file, "r") as f:
            for line in f:
                line = line.strip().split("#")[0].strip()
                if line:
                    for s in line.replace(",", " ").split():
                        s_clean = s.strip().upper()
                        if s_clean and s_clean not in symbols:
                            symbols.append(s_clean)
    return symbols


# ==============================================================================
# Yahoo Finance Fast Concurrent Fallback Quote Engine
# ==============================================================================
def fetch_yahoo_quotes(symbols: List[str]) -> Dict[str, float]:
    """High-speed concurrent quotes via Yahoo Finance chart API with User-Agent."""
    import concurrent.futures

    quotes: Dict[str, float] = {}

    def _fetch_single(sym: str):
        url = f"https://query1.finance.yahoo.com/v8/finance/chart/{sym}?interval=1d&range=1d"
        req = urllib.request.Request(
            url, headers={"User-Agent": "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7)"}
        )
        try:
            with urllib.request.urlopen(req, timeout=5) as resp:
                data = json.loads(resp.read().decode())
                meta = data["chart"]["result"][0]["meta"]
                px = meta.get("regularMarketPrice") or meta.get("chartPreviousClose")
                if px and float(px) > 0:
                    return sym, float(px)
        except Exception:
            pass
        return sym, None

    with concurrent.futures.ThreadPoolExecutor(max_workers=16) as executor:
        for sym, px in executor.map(_fetch_single, symbols):
            if px is not None:
                quotes[sym.upper()] = px
    return quotes


# ==============================================================================
# Interactive Brokers TWS / IB Gateway Client Wrapper
# ==============================================================================
def _load_ib_backend():
    """Imports ib_async (preferred) or ib_insync (legacy fallback)."""
    try:
        from ib_async import IB, Stock, MarketOrder, StopOrder
        return IB, Stock, MarketOrder, StopOrder
    except ImportError:
        try:
            from ib_insync import IB, Stock, MarketOrder, StopOrder
            return IB, Stock, MarketOrder, StopOrder
        except ImportError:
            raise RuntimeError(
                "Neither 'ib_async' nor 'ib_insync' is installed. Install via: pip3 install ib_async"
            )


class IBKRClient:
    """Thin, testable wrapper over ib_async.IB for Core-Satellite operations."""

    def __init__(
        self,
        host: str = "127.0.0.1",
        port: int = 7497,
        client_id: int = 1,
        account: str = "",
        timeout: float = 10.0,
        readonly: bool = False,
        ib_backend: Optional[Tuple[Any, Any, Any, Any]] = None,
    ):
        self.host = host
        self.port = int(port)
        self.client_id = int(client_id)
        self.requested_account = (account or "").strip()
        self.timeout = float(timeout)
        self.readonly = readonly
        self._ib_backend = ib_backend
        self.ib = None
        self.account = ""

    def _get_backend(self):
        if self._ib_backend is not None:
            return self._ib_backend
        self._ib_backend = _load_ib_backend()
        return self._ib_backend

    def connect(self) -> "IBKRClient":
        IB, _, _, _ = self._get_backend()
        self.ib = IB()
        self.ib.connect(
            self.host,
            self.port,
            clientId=self.client_id,
            timeout=self.timeout,
            readonly=self.readonly,
        )
        managed = list(self.ib.managedAccounts() or [])
        self.account = resolve_account(managed, self.requested_account)
        return self

    def disconnect(self) -> None:
        if self.ib is not None:
            try:
                if getattr(self.ib, "isConnected", lambda: True)():
                    self.ib.disconnect()
            except Exception:
                pass
            self.ib = None

    def __enter__(self) -> "IBKRClient":
        return self.connect()

    def __exit__(self, exc_type, exc, tb) -> None:
        self.disconnect()

    def get_account_state(self) -> Dict[str, Any]:
        summary = self.ib.accountSummary(self.account) if self.account else self.ib.accountSummary()
        metrics = extract_account_summary_metrics(summary, account=self.account)
        total_equity = metrics.get("NetLiquidation", 0.0)
        cash_avail = metrics.get("AvailableFunds", metrics.get("TotalCashValue", 0.0))

        portfolio_items = (
            self.ib.portfolio(self.account) if self.account else self.ib.portfolio()
        )
        positions_items = (
            self.ib.positions(self.account) if (not portfolio_items and self.account) else (
                self.ib.positions() if not portfolio_items else []
            )
        )
        clean_positions = extract_ibkr_positions(
            portfolio_items, positions_items=positions_items, account=self.account
        )
        return build_account_state(
            account_number=self.account or "IBKR_ACCOUNT",
            total_equity=total_equity,
            cash_avail=cash_avail,
            positions=clean_positions,
            is_simulation=False,
            port=self.port,
        )

    def get_quotes(self, symbols: List[str], batch_size: int = 40, wait_sec: float = 2.0) -> Dict[str, float]:
        """Fetches snapshot quotes via IBKR with delayed-frozen market data fallback."""
        _, Stock, _, _ = self._get_backend()
        quotes: Dict[str, float] = {}

        # Type 3 = delayed (falls back automatically if user lacks live L1 subscription)
        if hasattr(self.ib, "reqMarketDataType"):
            try:
                self.ib.reqMarketDataType(3)
            except Exception:
                pass

        for i in range(0, len(symbols), batch_size):
            chunk = symbols[i : i + batch_size]
            contracts = [Stock(to_ibkr_symbol(s), "SMART", "USD") for s in chunk]
            sym_map = {to_ibkr_symbol(s): s.upper() for s in chunk}
            try:
                qualified = self.ib.qualifyContracts(*contracts)
            except Exception as e:
                print(f"[IBKR Quotes] Warning: Contract qualification batch failed: {e}")
                continue

            valid_contracts = [c for c in (qualified or []) if getattr(c, "conId", 0)]
            if not valid_contracts:
                continue

            tickers = []
            for c in valid_contracts:
                try:
                    tickers.append(self.ib.reqMktData(c, "", True, False))
                except Exception:
                    pass

            if tickers:
                self.ib.sleep(wait_sec)
                for t in tickers:
                    c_sym = getattr(getattr(t, "contract", None), "symbol", "")
                    canon = sym_map.get(c_sym.upper(), from_ibkr_symbol(c_sym))
                    px = None
                    if hasattr(t, "marketPrice"):
                        mp = _safe_float(t.marketPrice(), default=0.0)
                        if mp > 0:
                            px = mp
                    if px is None:
                        for attr in ("last", "close", "bid", "ask"):
                            cand = _safe_float(getattr(t, attr, None), default=0.0)
                            if cand > 0:
                                px = cand
                                break
                    if px is not None and px > 0:
                        quotes[canon] = round(px, 4)

        return quotes

    def cancel_open_orders_for_symbol(self, symbol: str) -> int:
        """Cancels any active/GTC open orders (e.g. disaster stops) locking shares of `symbol`."""
        target_ibkr_sym = to_ibkr_symbol(symbol)
        # Refresh open orders across client sessions so prior GTC stops are visible
        if hasattr(self.ib, "reqOpenOrders"):
            try:
                self.ib.reqOpenOrders()
                self.ib.sleep(0.5)
            except Exception:
                pass

        cancelled = 0
        for trade in list(self.ib.openTrades() or []):
            contract = getattr(trade, "contract", None)
            order = getattr(trade, "order", None)
            order_status = getattr(getattr(trade, "orderStatus", None), "status", "")
            c_sym = to_ibkr_symbol(getattr(contract, "symbol", "") or "")
            o_acct = (getattr(order, "account", "") or "").strip()

            if self.account and o_acct and o_acct != self.account:
                continue
            if c_sym == target_ibkr_sym and (not order_status or order_status in ACTIVE_ORDER_STATUSES):
                oid = getattr(order, "orderId", "?")
                print(f"[IBKR Bridge] Cancelling conflicting open order #{oid} for {symbol} ({order_status or 'OPEN'})...")
                self.ib.cancelOrder(order)
                cancelled += 1

        if cancelled > 0:
            self.ib.sleep(0.5)
        return cancelled

    def _qualify_stock(self, symbol: str):
        _, Stock, _, _ = self._get_backend()
        contract = Stock(to_ibkr_symbol(symbol), "SMART", "USD")
        qualified = self.ib.qualifyContracts(contract)
        if not qualified or not getattr(contract, "conId", 0):
            raise RuntimeError(f"IBKR contract qualification failed for {symbol}")
        return contract

    def submit_sell_order(self, symbol: str, qty: int) -> Dict[str, Any]:
        _, _, MarketOrder, _ = self._get_backend()
        contract = self._qualify_stock(symbol)
        order = MarketOrder("SELL", int(qty), tif="DAY", transmit=True)
        if self.account:
            order.account = self.account
        trade = self.ib.placeOrder(contract, order)
        return {
            "order_id": getattr(getattr(trade, "order", order), "orderId", None),
            "symbol": symbol,
            "side": "SELL",
            "quantity": int(qty),
        }

    def submit_buy_order(
        self, symbol: str, qty: int, stop_loss_price: Optional[float] = None
    ) -> Dict[str, Any]:
        _, _, MarketOrder, StopOrder = self._get_backend()
        contract = self._qualify_stock(symbol)
        has_stop = (
            stop_loss_price is not None
            and isinstance(stop_loss_price, (int, float))
            and float(stop_loss_price) > 0
        )

        if has_stop:
            stop_val = round(float(stop_loss_price), 2)
            parent = MarketOrder("BUY", int(qty), tif="DAY", transmit=False)
            if self.account:
                parent.account = self.account
            parent_trade = self.ib.placeOrder(contract, parent)
            parent_id = getattr(getattr(parent_trade, "order", parent), "orderId", None)

            child = StopOrder(
                "SELL",
                int(qty),
                stop_val,
                parentId=parent_id,
                tif="GTC",
                transmit=True,
            )
            if self.account:
                child.account = self.account
            child_trade = self.ib.placeOrder(contract, child)
            return {
                "order_id": parent_id,
                "child_order_id": getattr(getattr(child_trade, "order", child), "orderId", None),
                "symbol": symbol,
                "side": "BUY",
                "quantity": int(qty),
                "stop_loss_price": stop_val,
            }

        order = MarketOrder("BUY", int(qty), tif="DAY", transmit=True)
        if self.account:
            order.account = self.account
        trade = self.ib.placeOrder(contract, order)
        return {
            "order_id": getattr(getattr(trade, "order", order), "orderId", None),
            "child_order_id": None,
            "symbol": symbol,
            "side": "BUY",
            "quantity": int(qty),
            "stop_loss_price": None,
        }

    def get_recent_orders(self) -> List[Dict[str, Any]]:
        if hasattr(self.ib, "reqOpenOrders"):
            try:
                self.ib.reqOpenOrders()
                self.ib.sleep(0.5)
            except Exception:
                pass

        seen = set()
        rows: List[Dict[str, Any]] = []
        all_trades = list(self.ib.trades() or []) + list(self.ib.openTrades() or [])
        for t in all_trades:
            order = getattr(t, "order", None)
            contract = getattr(t, "contract", None)
            status_obj = getattr(t, "orderStatus", None)
            oid = getattr(order, "orderId", None)
            perm_id = getattr(order, "permId", None)
            key = (oid, perm_id)
            if key in seen:
                continue
            seen.add(key)

            o_acct = (getattr(order, "account", "") or "").strip()
            if self.account and o_acct and o_acct != self.account:
                continue

            rows.append({
                "order_id": oid,
                "symbol": from_ibkr_symbol(getattr(contract, "symbol", "N/A") or "N/A"),
                "side": getattr(order, "action", "N/A"),
                "quantity": _safe_float(getattr(order, "totalQuantity", 0)),
                "filled": _safe_float(getattr(status_obj, "filled", 0)),
                "order_type": getattr(order, "orderType", "MKT"),
                "tif": getattr(order, "tif", ""),
                "stop_price": _safe_float(getattr(order, "auxPrice", 0)),
                "avg_fill_price": _safe_float(getattr(status_obj, "avgFillPrice", 0)),
                "status": getattr(status_obj, "status", "UNKNOWN"),
            })
        return rows


# ==============================================================================
# Subcommand Handlers
# ==============================================================================
def _add_conn_args(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--host", type=str, default=os.environ.get("IBKR_HOST", "127.0.0.1"),
                        help="IB Gateway / TWS host (default: 127.0.0.1)")
    parser.add_argument("--port", type=int, default=int(os.environ.get("IBKR_PORT", "7497")),
                        help="IBKR port: 7497 TWS Paper, 7496 TWS Live, 4002 GW Paper, 4001 GW Live")
    parser.add_argument("--client_id", type=int, default=int(os.environ.get("IBKR_CLIENT_ID", "1")),
                        help="IBKR API client ID")
    parser.add_argument("--account", type=str, default=os.environ.get("IBKR_ACCOUNT", ""),
                        help="Optional IBKR account code (for multi-account setups)")
    parser.add_argument("--timeout", type=float, default=10.0, help="Connection timeout in seconds")


def cmd_check(args) -> int:
    """Verifies TWS / IB Gateway API connectivity (exit 0 = healthy, 2 = unreachable)."""
    mode = describe_port_mode(args.port)
    print("--------------------------------------------------------------------------------")
    print("           INTERACTIVE BROKERS TWS / IB GATEWAY CONNECTIVITY CHECK              ")
    print("--------------------------------------------------------------------------------")
    print(f" Target Endpoint:   {args.host}:{args.port} ({mode}) | Client ID: {args.client_id}")

    try:
        with IBKRClient(
            host=args.host,
            port=args.port,
            client_id=args.client_id,
            account=args.account,
            timeout=args.timeout,
            readonly=True,
        ) as client:
            managed = list(client.ib.managedAccounts() or [])
            print(f" Managed Accounts:  {', '.join(managed) if managed else 'None reported'}")
            print(f" Active Account:    {client.account or 'Default'}")
            print("\n✅ IBKR TWS / Gateway connection HEALTHY.")
            return 0
    except Exception as e:
        print(f"\n❌ IBKR TWS / Gateway unreachable at {args.host}:{args.port}: {e}")
        print("Ensure TWS or IB Gateway is running and 'Enable ActiveX and Socket Clients' is enabled.")
        return 2


def cmd_sync(args) -> None:
    """Synchronizes live IBKR account balances & positions into ibkr_state.json."""
    out_file = args.out
    dry_run = args.dry_run

    print(f"\n[IBKR Sync] Target: {args.host}:{args.port} ({describe_port_mode(args.port)})...")

    if dry_run:
        state_out = build_simulated_state_from_portfolio("portfolio_coresat.json", port=args.port)
        with open(out_file, "w") as f:
            json.dump(state_out, f, indent=2)
        print(f"✅ Broker state written to: {out_file} (Mode: DRY RUN)")
        print(
            f"   Total Equity: ${state_out['total_capital']:.2f} | "
            f"Cash: ${state_out['cash_balance']:.2f} | Positions: {len(state_out['positions'])}"
        )
        return

    try:
        with IBKRClient(
            host=args.host,
            port=args.port,
            client_id=args.client_id,
            account=args.account,
            timeout=args.timeout,
            readonly=True,
        ) as client:
            state_out = client.get_account_state()

        with open(out_file, "w") as f:
            json.dump(state_out, f, indent=2)
        acct_tail = state_out["account_number"][-4:] if len(state_out["account_number"]) >= 4 else state_out["account_number"]
        print(f"✅ Real IBKR account synced to: {out_file}")
        print(
            f"   Account: ***{acct_tail} | Net Equity: ${state_out['total_capital']:.2f} | "
            f"Positions MV: ${state_out['positions_market_value']:.2f} | "
            f"Margin Debt: ${state_out['margin_debt']:.2f} | Positions: {len(state_out['positions'])}"
        )
    except Exception as e:
        print(f"❌ Error during IBKR sync: {e}")
        sys.exit(1)


def _print_cached_positions(state_file: str) -> None:
    if not os.path.exists(state_file):
        print(f"❌ No {state_file} found. Run: python3 ibkr_bridge.py sync")
        sys.exit(1)
    with open(state_file, "r") as f:
        state = json.load(f)
    positions = state.get("positions", [])
    total_equity = _safe_float(state.get("total_capital", 0.0))
    margin_debt = _safe_float(state.get("margin_debt", 0.0))
    acct_num = state.get("account_number", "UNKNOWN")
    is_sim = state.get("is_simulation", True)
    print(f" Account: {acct_num} (Mode: {'SIMULATION' if is_sim else 'CACHED LIVE'})")
    print(f" Net Liquidation Value (Equity): ${total_equity:,.2f}  |  Margin Debt: ${margin_debt:,.2f}")
    print("-" * 80)
    print(f"{'Symbol':<8} {'Shares':>10} {'Avg Cost':>14} {'Market Value':>16}")
    print("-" * 80)
    total_mv = 0.0
    for p in positions:
        sym = p.get("symbol", "")
        shs = _safe_float(p.get("shares", 0.0))
        cost = _safe_float(p.get("average_price", 0.0))
        mv = _safe_float(p.get("market_value", shs * cost))
        total_mv += mv
        print(f"{sym:<8} {shs:>10.3f} ${cost:>13.2f} ${mv:>15.2f}")
    print("-" * 80)
    print(f"Total Market Value: ${total_mv:,.2f} ({(total_mv / max(1.0, total_equity)) * 100:.1f}% gross exposure)\n")


def cmd_positions(args) -> None:
    """Fetches and displays live account balances, positions, and unrealized P&L from IBKR."""
    try:
        with IBKRClient(
            host=args.host,
            port=args.port,
            client_id=args.client_id,
            account=args.account,
            timeout=args.timeout,
            readonly=True,
        ) as client:
            state = client.get_account_state()

        clean_positions = state["positions"]
        total_equity = state["total_capital"]
        total_mv = state["positions_market_value"]
        margin_debt = state["margin_debt"]
        acct_num = state["account_number"]
        acct_tail = acct_num[-4:] if len(acct_num) >= 4 else acct_num
        total_open_pnl = sum(_safe_float(p.get("unrealized_pnl", 0.0)) for p in clean_positions)

        print("\n" + "=" * 96)
        print(f"                  INTERACTIVE BROKERS ({describe_port_mode(args.port)}) ACCOUNT POSITIONS                  ")
        print("=" * 96)
        print(f" Connected Account: ***{acct_tail}  |  Sync Time: {datetime.datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")
        print(f" Net Liquidation Value (Equity): ${total_equity:,.2f}")
        print(f" Gross Long Market Value:       ${total_mv:,.2f} ({(total_mv / max(1.0, total_equity)) * 100:.1f}% gross exposure)")
        print(f" Borrowed Margin Loan (Debt):   ${margin_debt:,.2f} ({(margin_debt / max(1.0, total_equity)) * 100:.1f}% leverage)")
        print(f" Total Unrealized P&L:          {'+' if total_open_pnl >= 0 else ''}${total_open_pnl:,.2f}")
        print("-" * 96)
        print(f"{'Symbol':<7} {'Shares':>8} {'Avg Cost':>12} {'Current Px':>12} {'Market Value':>14} {'Total P&L ($)':>16} {'Total P&L (%)':>16}")
        print("-" * 96)
        for p in clean_positions:
            upnl = _safe_float(p.get("unrealized_pnl", 0.0))
            upct = _safe_float(p.get("unrealized_pnl_pct", 0.0))
            sign = "+" if upnl >= 0 else ""
            print(
                f"{p['symbol']:<7} {p['shares']:>8.0f} ${p['average_price']:>11.2f} "
                f"${p.get('current_price', p['average_price']):>11.2f} ${p['market_value']:>13.2f} "
                f"{sign}${upnl:>14.2f} {sign}{upct:>14.2f}%"
            )
        print("-" * 96)
        print(f" Total: {len(clean_positions)} Position(s) | Gross Value: ${total_mv:,.2f} | Net Equity: ${total_equity:,.2f}")
        print("=" * 96 + "\n")
    except Exception as e:
        print(f"⚠️  Live IBKR connection failed ({e}). Falling back to local {args.state_file}:\n")
        _print_cached_positions(args.state_file)


def cmd_orders(args) -> None:
    """Fetches and displays open and recent session orders from IBKR."""
    try:
        with IBKRClient(
            host=args.host,
            port=args.port,
            client_id=args.client_id,
            account=args.account,
            timeout=args.timeout,
            readonly=True,
        ) as client:
            rows = client.get_recent_orders()
            acct_num = client.account or "IBKR"
            acct_tail = acct_num[-4:] if len(acct_num) >= 4 else acct_num

        print("\n" + "=" * 105)
        print(f"                 INTERACTIVE BROKERS ({describe_port_mode(args.port)}) OPEN & SESSION ORDERS                 ")
        print("=" * 105)
        print(f" Connected Account: ***{acct_tail}  |  Orders Found: {len(rows)}")
        print("-" * 105)
        print(f"{'Order ID':<10} {'Symbol':<8} {'Side':<6} {'Qty':>8} {'Filled':>8} {'Type':<6} {'TIF':<5} {'Stop Px':>10} {'Avg Fill':>10} {'Status':<16}")
        print("-" * 105)
        if not rows:
            print(" No open or recent session orders found.")
        else:
            for r in rows:
                stp_str = f"${r['stop_price']:.2f}" if r["stop_price"] > 0 else "-"
                avg_str = f"${r['avg_fill_price']:.2f}" if r["avg_fill_price"] > 0 else "-"
                print(
                    f"{str(r['order_id']):<10} {r['symbol']:<8} {r['side']:<6} "
                    f"{r['quantity']:>8.0f} {r['filled']:>8.0f} {r['order_type']:<6} "
                    f"{r['tif']:<5} {stp_str:>10} {avg_str:>10} {r['status']:<16}"
                )
        print("=" * 105 + "\n")
    except Exception as e:
        print(f"❌ Error fetching IBKR orders: {e}")
        sys.exit(1)


def cmd_quotes(args) -> None:
    """Fetches real-time quotes for candidate universe + core/defensive assets."""
    symbols = load_symbols_from_file(args.symbols_file)
    out_file = args.out
    dry_run = args.dry_run

    print(f"\n[IBKR Quotes] Fetching quotes for {len(symbols)} symbols...")
    quotes: Dict[str, float] = {}
    source = "yahoo_realtime"

    if not dry_run and not getattr(args, "yahoo_only", False):
        try:
            with IBKRClient(
                host=args.host,
                port=args.port,
                client_id=args.client_id,
                account=args.account,
                timeout=args.timeout,
                readonly=True,
            ) as client:
                quotes = client.get_quotes(symbols)
            if len(quotes) >= len(symbols) * 0.8:
                source = "ibkr"
                print(f"[IBKR Quotes] Retrieved {len(quotes)} quotes from IBKR TWS / Gateway.")
            elif quotes:
                source = "ibkr+yahoo"
                print(
                    f"[IBKR Quotes] IBKR returned {len(quotes)}/{len(symbols)} quotes; "
                    "supplementing remaining with Yahoo Finance."
                )
        except Exception as e:
            print(f"[IBKR Quotes] IBKR quote fetch unavailable ({e}); falling back to Yahoo Finance.")

    missing = [s for s in symbols if s not in quotes]
    if missing:
        y_quotes = fetch_yahoo_quotes(missing)
        quotes.update(y_quotes)
        if source not in ("ibkr", "ibkr+yahoo"):
            source = "yahoo_realtime"

    payload = {
        "generated_at": datetime.datetime.now().isoformat(),
        "source": source,
        "symbol_count": len(quotes),
        "quotes": quotes,
    }
    with open(out_file, "w") as f:
        json.dump(payload, f, indent=2)

    print(f"✅ Saved {len(quotes)} quotes to: {out_file} (Source: {source})")
    print(f"   Benchmark QQQ: ${quotes.get('QQQ', 0):.2f} | Defense GLD: ${quotes.get('GLD', 0):.2f}")


def _warn_if_market_closed() -> None:
    """Prints a prominent warning if submitting live DAY market orders outside US RTH."""
    try:
        try:
            from zoneinfo import ZoneInfo
            now_est = datetime.datetime.now(ZoneInfo("America/New_York"))
        except Exception:
            import pytz
            now_est = datetime.datetime.now(pytz.timezone("America/New_York"))
        weekday = now_est.weekday()
        time_val = now_est.time()
        market_open = (weekday < 5) and (datetime.time(9, 30) <= time_val <= datetime.time(16, 0))
        if not market_open:
            print("\n🚨 CRITICAL WARNING: US Stock Market is currently CLOSED!")
            print(f" Current New York Time: {now_est.strftime('%Y-%m-%d %I:%M:%S %p %Z')}")
            print(" Regular Trading Hours: Monday - Friday, 9:30 AM - 4:00 PM ET")
            print(" MARKET orders with DAY duration submitted now may wait until next open or be rejected.\n")
    except Exception:
        pass


def execute_order_plan_on_client(
    client: IBKRClient,
    plan: Dict[str, Any],
    settle_wait_sec: float = 3.0,
) -> Dict[str, List[Dict[str, Any]]]:
    """Executes a validated order plan on an already-connected IBKRClient (SELLs first, BUYs second)."""
    results: Dict[str, List[Dict[str, Any]]] = {"sells": [], "buys": [], "errors": []}

    sells = plan.get("sells", [])
    buys = plan.get("buys", [])

    if sells:
        print(f"\n--- [Phase 1/2] Executing {len(sells)} SELL Order(s) to Release Capital ---")
        for s in sells:
            sym = s["symbol"]
            qty = s["quantity"]
            try:
                client.cancel_open_orders_for_symbol(sym)
                print(f"  Submitting MARKET SELL: {qty} shares of {sym} (IBKR: {s['ibkr_symbol']})...")
                res = client.submit_sell_order(sym, qty)
                results["sells"].append(res)
                print(f"  ✅ Submitted SELL: {sym} (Order ID: {res.get('order_id')})")
            except Exception as e:
                print(f"  ❌ Error selling {sym}: {e}")
                results["errors"].append({"symbol": sym, "side": "SELL", "error": str(e)})

        if buys and settle_wait_sec > 0:
            print(f"Waiting {settle_wait_sec:.1f}s for IBKR sell fills and buying power release...")
            if hasattr(client.ib, "sleep"):
                client.ib.sleep(settle_wait_sec)
            else:
                time.sleep(settle_wait_sec)

    if buys:
        print(f"\n--- [Phase 2/2] Executing {len(buys)} BUY Order(s) ---")
        for b in buys:
            sym = b["symbol"]
            qty = b["quantity"]
            child_stop = b.get("child_stop_order")
            stop_px = child_stop["auxPrice"] if child_stop else None
            for w in b.get("warnings", []):
                print(f"  ⚠️  Warning for {sym}: {w}")
            try:
                if stop_px:
                    print(
                        f"  Submitting BUY + GTC STOP BRACKET: {qty} shares of {sym} "
                        f"(Stop Floor: ${stop_px:.2f})..."
                    )
                else:
                    print(f"  Submitting MARKET BUY: {qty} shares of {sym}...")
                res = client.submit_buy_order(sym, qty, stop_loss_price=stop_px)
                results["buys"].append(res)
                if res.get("child_order_id"):
                    print(
                        f"  ✅ Submitted BUY+STOP: {sym} "
                        f"(Parent ID: {res.get('order_id')}, Stop ID: {res.get('child_order_id')})"
                    )
                else:
                    print(f"  ✅ Submitted BUY: {sym} (Order ID: {res.get('order_id')})")
            except Exception as e:
                print(f"  ❌ Error buying {sym}: {e}")
                results["errors"].append({"symbol": sym, "side": "BUY", "error": str(e)})

    if hasattr(client.ib, "sleep"):
        client.ib.sleep(1.5)
    return results


def cmd_execute(args) -> None:
    """Executes structured orders from orders.json via Interactive Brokers TWS / IB Gateway."""
    orders_file = args.orders
    dry_run = args.dry_run
    max_order_usd = args.max_order_usd

    kf = check_kill_switch()
    if kf:
        print(f"\n🚨 EMERGENCY ABORT: Kill-switch file '{kf}' detected in workspace!")
        print("No orders will be executed. To resume, remove the kill-switch file.")
        sys.exit(1)

    if not os.path.exists(orders_file):
        print(f"❌ Orders file not found: {orders_file}")
        sys.exit(1)

    with open(orders_file, "r") as f:
        orders = json.load(f)

    if not orders:
        print("\nℹ️  No orders present in orders.json. Portfolio is in target balance.")
        return

    plan = prepare_execution_plan(orders, max_order_usd=max_order_usd)
    for b in plan["blocked"]:
        print(f"  🚫 {b['symbol']}: {b['reason']}")
    for sk in plan["skipped"]:
        print(f"  [Skip] {sk['side']} {sk['symbol']}: {sk['reason']}")

    sells = plan["sells"]
    buys = plan["buys"]
    mode_label = describe_port_mode(args.port)

    print("\n================================================================================")
    print("               INTERACTIVE BROKERS ORDER EXECUTION ENGINE                       ")
    print("================================================================================")
    print(f" Mode:            {'🟡 DRY RUN (Simulation - No real orders sent)' if dry_run else f'🔴 LIVE EXECUTION ({mode_label} PORT {args.port})'}")
    print(f" Endpoint:        {args.host}:{args.port} (Client ID: {args.client_id})")
    print(f" Orders Staged:   {len(sells) + len(buys)} actionable ({len(sells)} SELL, {len(buys)} BUY)")
    print(f" Max Single Order Ceiling: ${max_order_usd:.2f}")
    print("================================================================================\n")

    if dry_run:
        print("[Dry Run] Staging IBKR Order Plan:")
        for idx, o in enumerate(sells + buys, 1):
            stop_obj = o.get("child_stop_order")
            stop_str = f" | GTC Stop Floor: ${stop_obj['auxPrice']:.2f}" if stop_obj else ""
            print(
                f" [{idx:02d}] {o['side']:<4} {o['quantity']:>4} shs {o['symbol']:<6} "
                f"@ ~${o['estimated_price']:>7.2f} (${o['estimated_outlay']:>8.2f}) | "
                f"Reason: {o['reason']}{stop_str}"
            )
            for w in o.get("warnings", []):
                print(f"      ⚠️  {w}")
        print("\n✅ Dry run completed successfully. Order tickets validated against IBKR constraints.")
        return

    if not sells and not buys:
        print("ℹ️  No executable orders remain after safety filters.")
        return

    _warn_if_market_closed()

    try:
        with IBKRClient(
            host=args.host,
            port=args.port,
            client_id=args.client_id,
            account=args.account,
            timeout=args.timeout,
            readonly=False,
        ) as client:
            acct_tail = client.account[-4:] if len(client.account) >= 4 else (client.account or "DEFAULT")
            print(f"[Execution] Connected to IBKR Account: ***{acct_tail} ({args.host}:{args.port} / {mode_label})")
            results = execute_order_plan_on_client(client, plan)
    except Exception as e:
        print(f"❌ IBKR execution failed: {e}")
        sys.exit(1)

    print(
        f"\n✅ Order transmission sequence completed "
        f"({len(results['sells'])} sells, {len(results['buys'])} buys, {len(results['errors'])} errors)."
    )
    if results["errors"]:
        sys.exit(1)


# ==============================================================================
# Main CLI Dispatcher
# ==============================================================================
def main() -> None:
    parser = argparse.ArgumentParser(description="Interactive Brokers Core-Satellite Automated Trading Bridge")
    subparsers = parser.add_subparsers(dest="command", required=True)

    p_check = subparsers.add_parser("check", help="Verify TWS / IB Gateway API connectivity")
    _add_conn_args(p_check)

    p_sync = subparsers.add_parser("sync", help="Synchronize live IBKR equity & positions")
    p_sync.add_argument("--out", type=str, default=DEFAULT_STATE_FILE, help="Output state JSON file")
    p_sync.add_argument("--dry_run", type=lambda x: str(x).lower() == "true", default=True,
                        help="Dry run simulation")
    _add_conn_args(p_sync)

    p_pos = subparsers.add_parser("positions", help="Display live holdings, market value & P&L from IBKR")
    p_pos.add_argument("--state_file", type=str, default=DEFAULT_STATE_FILE,
                       help="Cached state JSON fallback path")
    _add_conn_args(p_pos)

    p_ord = subparsers.add_parser("orders", help="Display open and session orders from IBKR")
    _add_conn_args(p_ord)

    p_quote = subparsers.add_parser("quotes", help="Fetch real-time quotes")
    p_quote.add_argument("--symbols_file", type=str, default="symbols_broad.txt", help="Universe text file")
    p_quote.add_argument("--out", type=str, default=DEFAULT_QUOTES_FILE, help="Output quotes JSON file")
    p_quote.add_argument("--dry_run", type=lambda x: str(x).lower() == "true", default=False,
                         help="Skip IBKR API and use Yahoo fallback")
    p_quote.add_argument("--yahoo_only", action="store_true",
                         help="Use Yahoo Finance directly instead of IBKR snapshots")
    _add_conn_args(p_quote)

    p_exec = subparsers.add_parser("execute", help="Execute orders from orders.json via IBKR")
    p_exec.add_argument("--orders", type=str, default="orders.json", help="Structured orders JSON file")
    p_exec.add_argument("--dry_run", type=lambda x: str(x).lower() == "true", default=True,
                        help="Simulate without transmitting")
    p_exec.add_argument("--max_order_usd", type=float, default=5000.0, help="Single order dollar limit")
    _add_conn_args(p_exec)

    args = parser.parse_args()

    if args.command == "check":
        sys.exit(cmd_check(args))
    elif args.command == "sync":
        cmd_sync(args)
    elif args.command == "positions":
        cmd_positions(args)
    elif args.command == "orders":
        cmd_orders(args)
    elif args.command == "quotes":
        cmd_quotes(args)
    elif args.command == "execute":
        cmd_execute(args)


if __name__ == "__main__":
    main()
