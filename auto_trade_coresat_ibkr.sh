#!/usr/bin/env bash
# ==============================================================================
# Turnkey Interactive Brokers (IBKR) Automated Trading Engine for Core-Satellite
# ==============================================================================
# Usage:
#   # 1. Preview / Dry Run (Simulate execution with fresh quotes & state):
#   ./auto_trade_coresat_ibkr.sh --dry_run=true
#
#   # 2. Live Execution on IBKR Paper Account (TWS default port 7497):
#   ./auto_trade_coresat_ibkr.sh --dry_run=false --port=7497
#
#   # 3. Live Execution on Real IBKR Pro Account (TWS 7496 / IB Gateway 4001):
#   ./auto_trade_coresat_ibkr.sh --dry_run=false --port=7496
#
#   # 4. Force Immediate Rebalance (e.g. Month Start or Portfolio Reset):
#   ./auto_trade_coresat_ibkr.sh --force_rebalance --dry_run=true
# ==============================================================================

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

# Ensure PATH has Python and R binaries across macOS and Linux
export PATH="$HOME/.pyenv/shims:/opt/homebrew/Caskroom/miniforge/base/bin:$HOME/miniforge3/bin:$PATH:/usr/local/bin:/usr/bin:/opt/homebrew/bin"

# Load IBKR defaults from .env if present (CLI flags below override)
if [ -f ".env" ]; then
  set -a
  # shellcheck disable=SC1091
  source .env 2>/dev/null || true
  set +a
fi

# Default CLI parameters
DRY_RUN="true"
FORCE_REBALANCE="false"
RESET="false"
CAPITAL="auto"
SYMBOLS_FILE="symbols_broad.txt"
ORDERS_FILE="orders.json"
STATE_FILE="ibkr_state.json"
QUOTES_FILE="ibkr_quotes.json"
MAX_ORDER_USD="5000"

# IBKR TWS / IB Gateway connection defaults (7497 = TWS Paper for safety)
IBKR_HOST="${IBKR_HOST:-127.0.0.1}"
IBKR_PORT="${IBKR_PORT:-7497}"
IBKR_CLIENT_ID="${IBKR_CLIENT_ID:-1}"
IBKR_ACCOUNT="${IBKR_ACCOUNT:-}"
YAHOO_ONLY="false"

# Default Quantitative Alpha & Risk Parameters (Matches auto_trade_coresat_schwab.sh)
STOP_REALLOCATE="survivors"   # Reallocate stop proceeds to surviving winners
BEAR_SLEEVE="gld_sgov"        # Tactical GLD/SGOV safe-haven switch
TAX_AWARE="false"             # Unconstrained momentum execution
MAX_PER_INDUSTRY="5"          # Industry concentration cap: 5

# Parse CLI overrides
for arg in "$@"; do
  case $arg in
    --dry_run=*)
      DRY_RUN="${arg#*=}"
      ;;
    --force_rebalance)
      FORCE_REBALANCE="true"
      ;;
    --reset)
      RESET="true"
      FORCE_REBALANCE="true"
      ;;
    --capital=*)
      CAPITAL="${arg#*=}"
      ;;
    --auto_capital)
      CAPITAL="auto"
      ;;
    --symbols_file=*)
      SYMBOLS_FILE="${arg#*=}"
      ;;
    --max_order_usd=*)
      MAX_ORDER_USD="${arg#*=}"
      ;;
    --stop_reallocate=*)
      STOP_REALLOCATE="${arg#*=}"
      ;;
    --safe_haven_bear)
      BEAR_SLEEVE="gld_sgov"
      ;;
    --bear_sleeve=*)
      BEAR_SLEEVE="${arg#*=}"
      ;;
    --tax_aware)
      TAX_AWARE="true"
      ;;
    --tax_aware=*)
      TAX_AWARE="${arg#*=}"
      ;;
    --no_tax_aware)
      TAX_AWARE="false"
      ;;
    --max_per_industry=*)
      MAX_PER_INDUSTRY="${arg#*=}"
      ;;
    --host=*)
      IBKR_HOST="${arg#*=}"
      ;;
    --port=*)
      IBKR_PORT="${arg#*=}"
      ;;
    --client_id=*)
      IBKR_CLIENT_ID="${arg#*=}"
      ;;
    --account=*)
      IBKR_ACCOUNT="${arg#*=}"
      ;;
    --yahoo_only)
      YAHOO_ONLY="true"
      ;;
  esac
done

# Auto-scale single order safety ceiling if capital is numeric and large
if [ "$CAPITAL" != "auto" ] && [ -n "$CAPITAL" ] && [ "$MAX_ORDER_USD" = "5000" ]; then
  SUGGESTED_MAX=$(python3 -c "import sys; c=float('$CAPITAL'); print(int(max(5000, c * 0.45)))" 2>/dev/null || echo "5000")
  MAX_ORDER_USD="$SUGGESTED_MAX"
fi

IBKR_CONN_ARGS=(
  "--host=$IBKR_HOST"
  "--port=$IBKR_PORT"
  "--client_id=$IBKR_CLIENT_ID"
)
if [ -n "$IBKR_ACCOUNT" ]; then
  IBKR_CONN_ARGS+=("--account=$IBKR_ACCOUNT")
fi

mkdir -p "$SCRIPT_DIR/logs"
TIMESTAMP=$(date +"%Y%m%d_%H%M%S")
LOG_FILE="$SCRIPT_DIR/logs/ibkr_coresat_${TIMESTAMP}.log"

echo "================================================================================"
echo " INTERACTIVE BROKERS AUTOMATED TRADING PIPELINE (CORE-SATELLITE / OPTION D)     "
echo "================================================================================"
echo " Mode:          $([ "$DRY_RUN" = "false" ] && echo '🔴 LIVE EXECUTION' || echo '🟡 DRY RUN (Preview)')"
echo " IBKR Endpoint: $IBKR_HOST:$IBKR_PORT (Client ID: $IBKR_CLIENT_ID${IBKR_ACCOUNT:+, Account: $IBKR_ACCOUNT})"
echo " Capital Base:  $([ "$CAPITAL" = "auto" ] && echo '🌐 Auto-Sync (Real IBKR Equity)' || echo "\$$CAPITAL")"
echo " Watchlist:     $SYMBOLS_FILE"
echo " Force Reb:     $FORCE_REBALANCE"
echo " Stop Realloc:  $STOP_REALLOCATE"
echo " Bear Sleeve:   $BEAR_SLEEVE"
echo " Tax-Aware:     $TAX_AWARE"
echo " Max/Industry:  $MAX_PER_INDUSTRY"
echo " Max Order:     \$$MAX_ORDER_USD"
echo " Timestamp:     $(date)"
echo " Log Destination: $LOG_FILE"
echo "================================================================================"

# Step 0: Emergency Kill-Switch Check
if [ -f "STOP" ] || [ -f "HALT" ] || [ -f "EMERGENCY_STOP" ]; then
  echo "🚨 EMERGENCY ABORT: Kill-switch detected ('STOP' file present). Aborting pipeline."
  exit 1
fi

# Step 1: IBKR TWS / IB Gateway Connectivity Check
echo -e "\n[Step 1/5] Checking Interactive Brokers TWS / IB Gateway connectivity..."
if [ -f "ibkr_bridge.py" ]; then
  python3 ibkr_bridge.py check "${IBKR_CONN_ARGS[@]}" || {
    CHECK_STATUS=$?
    if [ "$DRY_RUN" = "false" ] && [ "$CHECK_STATUS" -ne 0 ]; then
      echo "❌ Live execution blocked: IBKR TWS / IB Gateway is unreachable at $IBKR_HOST:$IBKR_PORT."
      echo "Start TWS or IB Gateway with API socket access enabled and retry."
      exit 1
    else
      echo "⚠️  IBKR not reachable; continuing in DRY RUN simulation mode."
    fi
  }
fi

# Step 2: Account Balances & Position Synchronization
echo -e "\n[Step 2/5] Synchronizing IBKR balances and positions into $STATE_FILE..."
python3 ibkr_bridge.py sync --out="$STATE_FILE" --dry_run="$DRY_RUN" "${IBKR_CONN_ARGS[@]}"

# Step 3: Fetch Real-Time Market Quotes
echo -e "\n[Step 3/5] Fetching fresh market quotes for universe into $QUOTES_FILE..."
QUOTE_ARGS=(
  "--symbols_file=$SYMBOLS_FILE"
  "--out=$QUOTES_FILE"
  "--dry_run=$DRY_RUN"
)
if [ "$YAHOO_ONLY" = "true" ]; then
  QUOTE_ARGS+=("--yahoo_only")
fi
python3 ibkr_bridge.py quotes "${QUOTE_ARGS[@]}" "${IBKR_CONN_ARGS[@]}"

# Step 4: Run R Quantitative Signal Engine
echo -e "\n[Step 4/5] Executing 100% Stock Quantitative Momentum Model in R..."
rm -f "$ORDERS_FILE"
R_ARGS=(
  "--symbols_file=$SYMBOLS_FILE"
  "--broker_state=$STATE_FILE"
  "--quotes_file=$QUOTES_FILE"
  "--orders_out=$ORDERS_FILE"
  "--core_weight=0.00"
  "--core_asset=NONE"
)

if [ "$FORCE_REBALANCE" = "true" ]; then
  R_ARGS+=("--force_rebalance")
fi
if [ "$RESET" = "true" ]; then
  R_ARGS+=("--reset")
fi
if [ "$CAPITAL" = "auto" ]; then
  R_ARGS+=("--auto_capital")
elif [ -n "$CAPITAL" ]; then
  R_ARGS+=("--capital=$CAPITAL")
fi
if [ -n "$STOP_REALLOCATE" ]; then
  R_ARGS+=("--stop_reallocate=$STOP_REALLOCATE")
fi
if [ "$BEAR_SLEEVE" = "gld_sgov" ]; then
  R_ARGS+=("--safe_haven_bear")
elif [ -n "$BEAR_SLEEVE" ]; then
  R_ARGS+=("--bear_sleeve=$BEAR_SLEEVE")
fi
if [ "$TAX_AWARE" = "true" ]; then
  R_ARGS+=("--tax_aware")
fi
if [ -n "$MAX_PER_INDUSTRY" ]; then
  R_ARGS+=("--max_per_industry=$MAX_PER_INDUSTRY")
fi

Rscript core_satellite_signal.R "${R_ARGS[@]}"

# Step 4b: Optional FMP Institutional Consensus Enrichment
if [ -n "$FMP_API_KEY" ] || grep -q "FMP_API_KEY" .env 2>/dev/null; then
  echo -e "\n[Step 4b] Fetching Wall Street consensus targets and fundamental metrics (FMP)..."
  python3 fmp_client.py || true
fi

# Step 5: Execute Machine-Readable Orders via Interactive Brokers
echo -e "\n[Step 5/5] Processing order queue via Interactive Brokers TWS / IB Gateway..."
python3 ibkr_bridge.py execute \
  --orders="$ORDERS_FILE" \
  --dry_run="$DRY_RUN" \
  --max_order_usd="$MAX_ORDER_USD" \
  "${IBKR_CONN_ARGS[@]}"

echo "================================================================================"
echo " IBKR pipeline run completed successfully at $(date)."
echo "================================================================================"
