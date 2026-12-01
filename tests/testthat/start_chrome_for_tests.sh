#!/bin/bash
# start_chrome_for_tests.sh
# Script to start Chrome in debug mode for shinytest2 tests on Windows
# Pattern adapted from supeRcrit package
#
# Windows has a single-instance Chrome behavior that can interfere with
# chromote's automatic Chrome management. This script starts Chrome with
# a dedicated user data directory and remote debugging enabled.
#
# This script is optional: with LCQC_BROWSER_TESTS=true the browser tests start
# (and close) a headless Chrome of their own. Use it only if that does not work.
#
# Usage:
#   ./tests/testthat/start_chrome_for_tests.sh [port]
#
# Default port is 9515. After running this script, in R:
#   Sys.setenv(LCQC_BROWSER_TESTS = "true", CHROMOTE_CHROME_DEBUG_PORT = "9515")
#   devtools::test(filter = "shinytest2")
#
# The Chrome started here keeps its profile in the folder of the lcqc browser tests
# (see helper-browser.R), so the tests can recognise it: the test run that uses it
# closes it when it ends, and a later test run that does not use it closes it too.

set -e

PORT="${1:-9515}"

# Folder of the lcqc browser tests: the same as lcqc_browser_root() in helper-browser.R.
# It is always a folder named 'lcqc-browser-tests'; LCQC_BROWSER_TESTS_DIR names the place for it.
if [[ -n "${LCQC_BROWSER_TESTS_DIR}" ]]; then
    TMP_BASE="${LCQC_BROWSER_TESTS_DIR}"
elif [[ -n "${LOCALAPPDATA}" ]]; then
    TMP_BASE="${LOCALAPPDATA}/Temp"
else
    TMP_BASE="${TMPDIR:-/tmp}"
fi
TMP_BASE="${TMP_BASE//\\//}"
PROFILE_ROOT="${TMP_BASE%/}/lcqc-browser-tests"
USER_DATA_DIR="${PROFILE_ROOT}/manual-${PORT}"

# Find Chrome executable
find_chrome() {
    # Windows paths (via Git Bash / MSYS2)
    local chrome_paths=(
        "/c/Program Files/Google/Chrome/Application/chrome.exe"
        "/c/Program Files (x86)/Google/Chrome/Application/chrome.exe"
        "$LOCALAPPDATA/Google/Chrome/Application/chrome.exe"
        # Linux paths
        "/usr/bin/google-chrome"
        "/usr/bin/google-chrome-stable"
        "/usr/bin/chromium"
        "/usr/bin/chromium-browser"
        # macOS paths
        "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
    )

    for path in "${chrome_paths[@]}"; do
        if [[ -f "$path" ]]; then
            echo "$path"
            return 0
        fi
    done

    # Try which
    which google-chrome 2>/dev/null && return 0
    which chromium 2>/dev/null && return 0

    return 1
}

# Check if Chrome is already running on the port
check_existing() {
    curl -s "http://127.0.0.1:${PORT}/json/version" > /dev/null 2>&1
}

# Main
echo "=== LCQC Chrome Debug Launcher ==="
echo "Port: ${PORT}"
echo "User data dir: ${USER_DATA_DIR}"
echo ""

# Check if already running
if check_existing; then
    echo "Chrome is already running on port ${PORT}"
    echo ""
    echo "In R, run:"
    echo "  Sys.setenv(LCQC_BROWSER_TESTS = \"true\", CHROMOTE_CHROME_DEBUG_PORT = \"${PORT}\")"
    echo "  devtools::test(filter = \"shinytest2\")"
    exit 0
fi

# Find Chrome
CHROME_PATH=$(find_chrome) || {
    echo "ERROR: Could not find Chrome/Chromium installation"
    echo "Please install Google Chrome or Chromium"
    exit 1
}

echo "Found Chrome: ${CHROME_PATH}"
echo ""

# Create user data directory
mkdir -p "${USER_DATA_DIR}"

# Start Chrome
echo "Starting Chrome in debug mode..."
"${CHROME_PATH}" \
    --remote-debugging-port="${PORT}" \
    --user-data-dir="${USER_DATA_DIR}" \
    --no-first-run \
    --no-default-browser-check \
    --disable-background-networking \
    --disable-client-side-phishing-detection \
    --disable-default-apps \
    --disable-extensions \
    --disable-hang-monitor \
    --disable-popup-blocking \
    --disable-prompt-on-repost \
    --disable-sync \
    --disable-translate \
    --metrics-recording-only \
    --safebrowsing-disable-auto-update \
    --headless=new \
    &

CHROME_PID=$!
echo "Chrome started with PID: ${CHROME_PID}"

# Wait for Chrome to be ready
echo "Waiting for Chrome to be ready..."
for i in {1..20}; do
    if check_existing; then
        echo ""
        echo "=== Chrome is ready! ==="
        echo ""
        echo "In R, run:"
        echo "  Sys.setenv(LCQC_BROWSER_TESTS = \"true\", CHROMOTE_CHROME_DEBUG_PORT = \"${PORT}\")"
        echo "  devtools::test(filter = \"shinytest2\")"
        echo ""
        echo "The test run that uses this Chrome closes it when it ends; a later test run"
        echo "that does not use it closes it too. To stop it yourself:"
        echo "  kill ${CHROME_PID}"
        echo "  # or close the terminal"
        exit 0
    fi
    sleep 0.5
    echo -n "."
done

echo ""
echo "WARNING: Chrome may not have started correctly"
echo "Check if it's running with: curl http://127.0.0.1:${PORT}/json/version"
exit 1
