#!/usr/bin/env python3
"""Entry point for the BAPTA local web app (`python app.py [--port 8766]`)."""

from bapta.web import create_app, main, run_server

__all__ = ["create_app", "run_server", "main"]

if __name__ == "__main__":
    main()
