#!/usr/bin/env python3
"""
Unit & Integration Test Suite for IBKR Core-Satellite Bridge (`ibkr_bridge.py`)
Tests:
  1. Symbol normalization (Yahoo/R <-> IBKR class-share symbols)
  2. Account selection, summary extraction, margin debt calculation & positions schema
  3. Dry-run simulation fallback from portfolio_coresat.json
  4. Order plan filtering: sell-first sequencing, Core ETF blocklist, whole shares, max_order_usd
  5. Parent Market BUY + Child GTC Disaster STOP bracket spec & inverted-stop warning
  6. Mocked IBKRClient end-to-end execution (cancels open GTC stops before sells, atomic parent-child)
  7. Mocked IBKRClient sync, quotes, and recent orders
  8. Kill-switch detection and CLI dry-run smoke checks
"""

import os
import sys
import json
import types
import unittest
import tempfile
import subprocess
from types import SimpleNamespace

# Ensure repository root is importable
REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, REPO_ROOT)

import ibkr_bridge


class FakeStock:
    def __init__(self, symbol, exchange, currency):
        self.symbol = symbol
        self.exchange = exchange
        self.currency = currency
        self.secType = "STK"
        self.conId = 0


class FakeOrder:
    def __init__(self, orderType, action, totalQuantity, auxPrice=0.0, **kwargs):
        self.orderType = orderType
        self.action = action
        self.totalQuantity = totalQuantity
        self.auxPrice = auxPrice
        self.tif = kwargs.get("tif", "DAY")
        self.transmit = kwargs.get("transmit", True)
        self.parentId = kwargs.get("parentId", 0)
        self.account = kwargs.get("account", "")
        self.orderId = kwargs.get("orderId", 0)
        self.permId = kwargs.get("permId", 0)


def FakeMarketOrder(action, totalQuantity, **kwargs):
    return FakeOrder("MKT", action, totalQuantity, **kwargs)


def FakeStopOrder(action, totalQuantity, stopPrice, **kwargs):
    return FakeOrder("STP", action, totalQuantity, auxPrice=stopPrice, **kwargs)


class FakeIB:
    """In-memory mock of ib_async.IB for deterministic unit tests."""

    def __init__(self):
        self.connected = False
        self.next_order_id = 100
        self.managed_accounts = ["DU1234567", "DU9999999"]
        self.summary_items = []
        self.portfolio_items = []
        self.position_items = []
        self.open_trades = []
        self.all_trades = []
        self.placed_orders = []
        self.cancelled_orders = []
        self.events = []
        self.quote_prices = {}
        self.market_data_type = None

    def connect(self, host, port, clientId=1, timeout=10, readonly=False):
        self.connected = True
        self.connect_args = (host, port, clientId, timeout, readonly)

    def isConnected(self):
        return self.connected

    def disconnect(self):
        self.connected = False

    def managedAccounts(self):
        return list(self.managed_accounts)

    def accountSummary(self, account=""):
        return list(self.summary_items)

    def portfolio(self, account=""):
        return list(self.portfolio_items)

    def positions(self, account=""):
        return list(self.position_items)

    def reqOpenOrders(self):
        self.events.append(("reqOpenOrders",))

    def openTrades(self):
        return list(self.open_trades)

    def trades(self):
        return list(self.all_trades)

    def cancelOrder(self, order):
        self.cancelled_orders.append(order)
        self.events.append(("cancelOrder", order.orderId))

    def qualifyContracts(self, *contracts):
        for idx, c in enumerate(contracts, 1):
            c.conId = 5000 + idx
        return list(contracts)

    def placeOrder(self, contract, order):
        self.next_order_id += 1
        order.orderId = self.next_order_id
        trade = SimpleNamespace(
            contract=contract,
            order=order,
            orderStatus=SimpleNamespace(status="Submitted", filled=0, avgFillPrice=0.0),
        )
        self.placed_orders.append((contract, order))
        self.events.append(("placeOrder", contract.symbol, order.action, order.orderType, order.totalQuantity, order.transmit, order.parentId))
        return trade

    def reqMarketDataType(self, mdt):
        self.market_data_type = mdt

    def reqMktData(self, contract, genericTickList="", snapshot=False, regulatorySnapshot=False):
        px = self.quote_prices.get(contract.symbol, float("nan"))
        return SimpleNamespace(
            contract=contract,
            last=px,
            close=px,
            marketPrice=lambda p=px: p,
        )

    def sleep(self, sec=0):
        pass


class TestIBKRCoreSatBridge(unittest.TestCase):

    def test_symbol_normalization(self):
        self.assertEqual(ibkr_bridge.to_ibkr_symbol("BRK-B"), "BRK B")
        self.assertEqual(ibkr_bridge.to_ibkr_symbol("brk.b"), "BRK B")
        self.assertEqual(ibkr_bridge.to_ibkr_symbol("NVDA"), "NVDA")
        self.assertEqual(ibkr_bridge.from_ibkr_symbol("BRK B"), "BRK-B")
        self.assertEqual(ibkr_bridge.from_ibkr_symbol("nvda"), "NVDA")

    def test_port_mode_labels(self):
        self.assertEqual(ibkr_bridge.describe_port_mode(7497), "PAPER")
        self.assertEqual(ibkr_bridge.describe_port_mode(4002), "PAPER")
        self.assertEqual(ibkr_bridge.describe_port_mode(7496), "LIVE")
        self.assertEqual(ibkr_bridge.describe_port_mode(4001), "LIVE")
        self.assertEqual(ibkr_bridge.describe_port_mode(9999), "CUSTOM")

    def test_resolve_account_selection_and_validation(self):
        self.assertEqual(ibkr_bridge.resolve_account(["DU111", "DU222"]), "DU111")
        self.assertEqual(ibkr_bridge.resolve_account(["DU111", "DU222"], "DU222"), "DU222")
        with self.assertRaises(ValueError):
            ibkr_bridge.resolve_account(["DU111"], "DU999")

    def test_account_summary_and_margin_state(self):
        summary = [
            SimpleNamespace(account="DU1234567", tag="NetLiquidation", value="10000.00", currency="USD"),
            SimpleNamespace(account="DU1234567", tag="AvailableFunds", value="4500.00", currency="USD"),
            SimpleNamespace(account="DU1234567", tag="TotalCashValue", value="-5000.00", currency="USD"),
            SimpleNamespace(account="DU9999999", tag="NetLiquidation", value="99999.00", currency="USD"),
        ]
        metrics = ibkr_bridge.extract_account_summary_metrics(summary, account="DU1234567")
        self.assertEqual(metrics["NetLiquidation"], 10000.0)
        self.assertEqual(metrics["AvailableFunds"], 4500.0)

        portfolio_items = [
            SimpleNamespace(
                account="DU1234567",
                contract=SimpleNamespace(symbol="NVDA", secType="STK"),
                position=50.0,
                averageCost=140.0,
                marketPrice=150.0,
                marketValue=7500.0,
                unrealizedPNL=500.0,
            ),
            SimpleNamespace(
                account="DU1234567",
                contract=SimpleNamespace(symbol="BRK B", secType="STK"),
                position=15.0,
                averageCost=480.0,
                marketPrice=500.0,
                marketValue=7500.0,
                unrealizedPNL=300.0,
            ),
            # Option contract should be ignored by stock engine
            SimpleNamespace(
                account="DU1234567",
                contract=SimpleNamespace(symbol="NVDA", secType="OPT"),
                position=1.0,
                averageCost=10.0,
                marketPrice=12.0,
                marketValue=1200.0,
                unrealizedPNL=200.0,
            ),
        ]
        positions = ibkr_bridge.extract_ibkr_positions(portfolio_items, account="DU1234567")
        self.assertEqual(len(positions), 2)
        self.assertEqual(positions[1]["symbol"], "BRK-B")

        state = ibkr_bridge.build_account_state(
            account_number="DU1234567",
            total_equity=metrics["NetLiquidation"],
            cash_avail=metrics["AvailableFunds"],
            positions=positions,
            is_simulation=False,
            port=7497,
        )
        # 15,000 MV on 10,000 equity => 5,000 margin debt, -5,000 signed cash (matches schwab_bridge.py)
        self.assertEqual(state["broker"], "ibkr")
        self.assertEqual(state["total_capital"], 10000.0)
        self.assertEqual(state["positions_market_value"], 15000.0)
        self.assertEqual(state["margin_debt"], 5000.0)
        self.assertEqual(state["cash_balance"], -5000.0)
        self.assertFalse(state["is_simulation"])

    def test_simulated_state_from_portfolio_coresat(self):
        sample_port = {
            "total_capital": 12000.0,
            "cash_balance": 2000.0,
            "defensive_position": {"symbol": "GLD", "shares": 5, "entry_price": 300.0},
            "satellite_positions": [
                {"symbol": "NVDA", "shares": 20, "entry_price": 150.0},
                {"symbol": "AMD", "shares": 30, "entry_price": 200.0},
            ],
        }
        with tempfile.NamedTemporaryFile("w+", delete=False, suffix=".json") as f:
            json.dump(sample_port, f)
            temp_path = f.name
        try:
            state = ibkr_bridge.build_simulated_state_from_portfolio(temp_path, port=7497)
            self.assertTrue(state["is_simulation"])
            self.assertEqual(state["total_capital"], 12000.0)
            self.assertEqual(state["cash_balance"], 2000.0)
            self.assertEqual(len(state["positions"]), 3)
            self.assertEqual(state["positions_market_value"], 10500.0)
            self.assertEqual(state["margin_debt"], 0.0)
        finally:
            if os.path.exists(temp_path):
                os.remove(temp_path)

    def test_prepare_execution_plan_filters_and_orders(self):
        orders = [
            {"symbol": "QQQ", "side": "BUY", "shares": 10.0, "shares_whole": 10, "estimated_price": 500.0, "estimated_outlay": 5000.0, "reason": "CORE"},
            {"symbol": "QLD", "side": "BUY", "shares": 10.0, "shares_whole": 10, "estimated_price": 100.0, "estimated_outlay": 1000.0, "reason": "CORE"},
            {"symbol": "NVDA", "side": "BUY", "shares": 10.4, "shares_whole": 10, "estimated_price": 150.0, "estimated_outlay": 1500.0, "reason": "TOP_5_RS_SATELLITE_ENTRANT", "stop_loss_price": 112.50},
            {"symbol": "BKNG", "side": "BUY", "shares": 0.4, "shares_whole": 0, "estimated_price": 5000.0, "estimated_outlay": 2000.0, "reason": "FRACTIONAL"},
            {"symbol": "EXPENSIVE", "side": "BUY", "shares": 100.0, "shares_whole": 100, "estimated_price": 100.0, "estimated_outlay": 10000.0, "reason": "TOO_BIG"},
            {"symbol": "GLD", "side": "BUY", "shares": 4.0, "shares_whole": 4, "estimated_price": 300.0, "estimated_outlay": 1200.0, "reason": "PARK_VOL_TARGET_BUFFER", "stop_loss_price": None},
            {"symbol": "MU", "side": "SELL", "shares": 15.0, "shares_whole": 15, "estimated_price": 110.0, "estimated_outlay": 1650.0, "reason": "ROTATE_OUT", "stop_loss_price": None},
        ]
        plan = ibkr_bridge.prepare_execution_plan(orders, max_order_usd=5000.0)

        self.assertEqual(len(plan["blocked"]), 2)
        self.assertEqual({b["symbol"] for b in plan["blocked"]}, {"QQQ", "QLD"})

        self.assertEqual(len(plan["skipped"]), 2)
        self.assertEqual({s["symbol"] for s in plan["skipped"]}, {"BKNG", "EXPENSIVE"})

        self.assertEqual(len(plan["sells"]), 1)
        self.assertEqual(plan["sells"][0]["symbol"], "MU")
        self.assertIsNone(plan["sells"][0]["child_stop_order"])
        self.assertTrue(plan["sells"][0]["parent_order"]["transmit"])

        self.assertEqual(len(plan["buys"]), 2)
        nvda_spec = plan["buys"][0]
        self.assertEqual(nvda_spec["symbol"], "NVDA")
        self.assertFalse(nvda_spec["parent_order"]["transmit"])
        self.assertIsNotNone(nvda_spec["child_stop_order"])
        self.assertEqual(nvda_spec["child_stop_order"]["orderType"], "STP")
        self.assertEqual(nvda_spec["child_stop_order"]["auxPrice"], 112.50)
        self.assertEqual(nvda_spec["child_stop_order"]["tif"], "GTC")
        self.assertTrue(nvda_spec["child_stop_order"]["transmit"])

        gld_spec = plan["buys"][1]
        self.assertEqual(gld_spec["symbol"], "GLD")
        self.assertIsNone(gld_spec["child_stop_order"])
        self.assertTrue(gld_spec["parent_order"]["transmit"])

    def test_inverted_stop_warning(self):
        spec = ibkr_bridge.build_ibkr_order_spec(
            symbol="AMD", side="BUY", qty=10, stop_loss_price=160.0, estimated_price=150.0, estimated_outlay=1500.0
        )
        self.assertEqual(len(spec["warnings"]), 1)
        self.assertIn("Stop price", spec["warnings"][0])

    def test_mocked_ibkr_client_execution_flow(self):
        fake_ib = FakeIB()
        # Existing GTC disaster stop for MU that must be cancelled before selling MU
        fake_ib.open_trades = [
            SimpleNamespace(
                contract=SimpleNamespace(symbol="MU"),
                order=FakeOrder("STP", "SELL", 15, auxPrice=85.0, tif="GTC", orderId=42, account="DU1234567"),
                orderStatus=SimpleNamespace(status="PreSubmitted"),
            ),
            # Unrelated open stop for AMD must NOT be cancelled
            SimpleNamespace(
                contract=SimpleNamespace(symbol="AMD"),
                order=FakeOrder("STP", "SELL", 10, auxPrice=120.0, tif="GTC", orderId=43, account="DU1234567"),
                orderStatus=SimpleNamespace(status="PreSubmitted"),
            ),
        ]

        backend = (lambda: fake_ib, FakeStock, FakeMarketOrder, FakeStopOrder)
        orders = [
            {"symbol": "NVDA", "side": "BUY", "shares": 10, "shares_whole": 10, "estimated_price": 150.0, "estimated_outlay": 1500.0, "reason": "ENTRANT", "stop_loss_price": 112.5},
            {"symbol": "BRK-B", "side": "BUY", "shares": 3, "shares_whole": 3, "estimated_price": 450.0, "estimated_outlay": 1350.0, "reason": "DEFENSIVE", "stop_loss_price": None},
            {"symbol": "MU", "side": "SELL", "shares": 15, "shares_whole": 15, "estimated_price": 110.0, "estimated_outlay": 1650.0, "reason": "EXIT"},
        ]
        plan = ibkr_bridge.prepare_execution_plan(orders, max_order_usd=5000.0)

        with ibkr_bridge.IBKRClient(host="127.0.0.1", port=7497, client_id=1, account="DU1234567", ib_backend=backend) as client:
            res = ibkr_bridge.execute_order_plan_on_client(client, plan, settle_wait_sec=0.0)

        self.assertEqual(len(res["errors"]), 0)
        self.assertEqual(len(res["sells"]), 1)
        self.assertEqual(len(res["buys"]), 2)

        # Verify MU's open stop (#42) was cancelled, AMD's (#43) was untouched
        self.assertEqual([o.orderId for o in fake_ib.cancelled_orders], [42])

        # Verify exact sequence: reqOpenOrders -> cancelOrder(42) -> SELL MU -> BUY NVDA (transmit=False) -> STP NVDA (parentId=102, transmit=True) -> BUY BRK B (transmit=True)
        expected_events = [
            ("reqOpenOrders",),
            ("cancelOrder", 42),
            ("placeOrder", "MU", "SELL", "MKT", 15, True, 0),
            ("placeOrder", "NVDA", "BUY", "MKT", 10, False, 0),
            ("placeOrder", "NVDA", "SELL", "STP", 10, True, 102),
            ("placeOrder", "BRK B", "BUY", "MKT", 3, True, 0),
        ]
        self.assertEqual(fake_ib.events, expected_events)

        # Verify account code propagated onto every placed order
        for _, o in fake_ib.placed_orders:
            self.assertEqual(o.account, "DU1234567")

    def test_mocked_ibkr_quotes_and_orders(self):
        fake_ib = FakeIB()
        fake_ib.quote_prices = {"QQQ": 520.25, "GLD": 280.50, "BRK B": 490.00}
        fake_ib.all_trades = [
            SimpleNamespace(
                contract=SimpleNamespace(symbol="BRK B"),
                order=FakeOrder("MKT", "BUY", 3, tif="DAY", orderId=201, permId=9001, account="DU1234567"),
                orderStatus=SimpleNamespace(status="Filled", filled=3, avgFillPrice=489.5),
            )
        ]
        backend = (lambda: fake_ib, FakeStock, FakeMarketOrder, FakeStopOrder)

        with ibkr_bridge.IBKRClient(account="DU1234567", ib_backend=backend) as client:
            quotes = client.get_quotes(["QQQ", "GLD", "BRK-B"], batch_size=10, wait_sec=0.0)
            orders = client.get_recent_orders()

        self.assertEqual(fake_ib.market_data_type, 3)
        self.assertEqual(quotes, {"QQQ": 520.25, "GLD": 280.50, "BRK-B": 490.00})
        self.assertEqual(len(orders), 1)
        self.assertEqual(orders[0]["symbol"], "BRK-B")
        self.assertEqual(orders[0]["status"], "Filled")

    def test_kill_switch_detection(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            self.assertIsNone(ibkr_bridge.check_kill_switch(base_dir=tmpdir))
            stop_path = os.path.join(tmpdir, "STOP")
            with open(stop_path, "w") as f:
                f.write("halt")
            self.assertEqual(ibkr_bridge.check_kill_switch(base_dir=tmpdir), "STOP")

    def test_cli_dry_run_sync_and_execute(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            state_out = os.path.join(tmpdir, "ibkr_state.json")
            orders_in = os.path.join(tmpdir, "orders.json")
            with open(orders_in, "w") as f:
                json.dump([
                    {"symbol": "NVDA", "side": "BUY", "shares": 5.2, "shares_whole": 5, "estimated_price": 150.0, "estimated_outlay": 750.0, "reason": "ENTRANT", "stop_loss_price": 112.5},
                    {"symbol": "QLD", "side": "BUY", "shares": 5.0, "shares_whole": 5, "estimated_price": 100.0, "estimated_outlay": 500.0, "reason": "BLOCKED"},
                ], f)

            sync_proc = subprocess.run(
                [sys.executable, os.path.join(REPO_ROOT, "ibkr_bridge.py"), "sync", f"--out={state_out}", "--dry_run=true"],
                cwd=tmpdir,
                capture_output=True,
                text=True,
            )
            self.assertEqual(sync_proc.returncode, 0, msg=sync_proc.stderr)
            self.assertTrue(os.path.exists(state_out))
            with open(state_out, "r") as f:
                st = json.load(f)
            self.assertEqual(st["broker"], "ibkr")
            self.assertTrue(st["is_simulation"])

            exec_proc = subprocess.run(
                [sys.executable, os.path.join(REPO_ROOT, "ibkr_bridge.py"), "execute", f"--orders={orders_in}", "--dry_run=true"],
                cwd=tmpdir,
                capture_output=True,
                text=True,
            )
            self.assertEqual(exec_proc.returncode, 0, msg=exec_proc.stderr)
            self.assertIn("DRY RUN", exec_proc.stdout)
            self.assertIn("NVDA", exec_proc.stdout)
            self.assertIn("GTC Stop Floor: $112.50", exec_proc.stdout)
            self.assertIn("Prohibited Core ETF", exec_proc.stdout)


if __name__ == "__main__":
    unittest.main()
