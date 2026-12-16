#!/usr/bin/env bash
# BAPTA double-click launcher for macOS.
# Automatically finds an existing environment (.venv, conda "bapta", or system Python 3)
# or creates .venv and installs requirements.txt on first launch.

set -u
cd "$(dirname "$0")" || exit 1

PORT=8766
URL="http://127.0.0.1:${PORT}"

export PATH="/opt/homebrew/bin:/usr/local/bin:/opt/homebrew/anaconda3/bin:/opt/homebrew/Caskroom/miniconda/base/bin:$HOME/miniconda3/bin:$HOME/anaconda3/bin:$PATH"
export MPLBACKEND="Agg"

pause_on_exit() {
  echo ""
  read -r -n 1 -s -p "Press any key to close this window..."
  echo ""
}

# If BAPTA is already running on this port, open the browser tab
if command -v lsof >/dev/null 2>&1 && lsof -iTCP:"$PORT" -sTCP:LISTEN -n -P >/dev/null 2>&1; then
  echo "BAPTA is already running at $URL — opening browser..."
  open "$URL"
  exit 0
fi

# 1. Pick the best available Python interpreter
PYTHON=""
if [ -x ".venv/bin/python" ]; then
  PYTHON=".venv/bin/python"
elif [ -x "$HOME/miniconda3/envs/bapta/bin/python" ]; then
  PYTHON="$HOME/miniconda3/envs/bapta/bin/python"
elif [ -x "$HOME/anaconda3/envs/bapta/bin/python" ]; then
  PYTHON="$HOME/anaconda3/envs/bapta/bin/python"
elif [ -x "/opt/homebrew/anaconda3/envs/bapta/bin/python" ]; then
  PYTHON="/opt/homebrew/anaconda3/envs/bapta/bin/python"
elif [ -x "/opt/homebrew/Caskroom/miniconda/base/envs/bapta/bin/python" ]; then
  PYTHON="/opt/homebrew/Caskroom/miniconda/base/envs/bapta/bin/python"
elif command -v python3 >/dev/null 2>&1; then
  PYTHON="$(command -v python3)"
fi

if [ -z "$PYTHON" ]; then
  echo "ERROR: Python 3 was not found on this Mac."
  echo "Install Python 3.12 from https://www.python.org/downloads/ and double-click BAPTA.command again."
  pause_on_exit
  exit 1
fi

# 2. Verify required packages; create .venv automatically if missing
if ! "$PYTHON" -c "import flask, numpy, pandas, scipy, matplotlib, PIL, pyabf" >/dev/null 2>&1; then
  echo "BAPTA dependencies are not installed in: $PYTHON"
  echo "Creating a local virtual environment (.venv) and installing requirements.txt..."
  echo "(This only runs once and may take a minute.)"
  echo ""
  if [ ! -x ".venv/bin/python" ]; then
    "$PYTHON" -m venv .venv || {
      echo "ERROR: Could not create .venv."
      pause_on_exit
      exit 1
    }
  fi
  PYTHON=".venv/bin/python"
  "$PYTHON" -m pip install --upgrade pip
  "$PYTHON" -m pip install -r requirements.txt || {
    echo "ERROR: Failed to install dependencies from requirements.txt."
    pause_on_exit
    exit 1
  }
  echo ""
  echo "Environment ready."
fi

echo "Starting BAPTA using: $PYTHON"
"$PYTHON" app.py --port "$PORT"
STATUS=$?

if [ "$STATUS" -ne 0 ] && [ "$STATUS" -ne 130 ]; then
  echo ""
  echo "BAPTA exited with code $STATUS."
  pause_on_exit
fi
exit "$STATUS"
