@echo off
setlocal enabledelayedexpansion
rem BAPTA double-click launcher for Windows.
rem Automatically finds an existing environment (.venv, conda "bapta", or system Python 3)
rem or creates .venv and installs requirements.txt on first launch.

cd /d "%~dp0"
set "PORT=8766"
set "URL=http://127.0.0.1:%PORT%"
set "MPLBACKEND=Agg"

netstat -ano 2>nul | findstr /R /C:":%PORT% .*LISTENING" >nul 2>&1
if %errorlevel%==0 (
    echo BAPTA is already running at %URL% -- opening browser...
    start "" "%URL%"
    exit /b 0
)

set "PYTHON="
if exist ".venv\Scripts\python.exe" set "PYTHON=.venv\Scripts\python.exe"
if not defined PYTHON if exist "%USERPROFILE%\miniconda3\envs\bapta\python.exe" set "PYTHON=%USERPROFILE%\miniconda3\envs\bapta\python.exe"
if not defined PYTHON if exist "%USERPROFILE%\anaconda3\envs\bapta\python.exe" set "PYTHON=%USERPROFILE%\anaconda3\envs\bapta\python.exe"
if not defined PYTHON if exist "%LOCALAPPDATA%\miniconda3\envs\bapta\python.exe" set "PYTHON=%LOCALAPPDATA%\miniconda3\envs\bapta\python.exe"
if not defined PYTHON if exist "%LOCALAPPDATA%\anaconda3\envs\bapta\python.exe" set "PYTHON=%LOCALAPPDATA%\anaconda3\envs\bapta\python.exe"

if not defined PYTHON (
    where py >nul 2>&1
    if !errorlevel!==0 (
        for /f "delims=" %%P in ('py -3.12 -c "import sys; print(sys.executable)" 2^>nul') do set "PYTHON=%%P"
        if not defined PYTHON (
            for /f "delims=" %%P in ('py -3 -c "import sys; print(sys.executable)" 2^>nul') do set "PYTHON=%%P"
        )
    )
)
if not defined PYTHON (
    where python >nul 2>&1
    if !errorlevel!==0 (
        for /f "delims=" %%P in ('python -c "import sys; print(sys.executable)" 2^>nul') do set "PYTHON=%%P"
    )
)

if not defined PYTHON (
    echo ERROR: Python 3 was not found on this computer.
    echo Install Python 3.12 from https://www.python.org/downloads/ ^(check "Add python.exe to PATH"^)
    echo and double-click BAPTA.bat again.
    echo.
    pause
    exit /b 1
)

"%PYTHON%" -c "import flask, numpy, pandas, scipy, matplotlib, PIL, pyabf" >nul 2>&1
if errorlevel 1 (
    echo BAPTA dependencies are not installed in: %PYTHON%
    echo Creating a local virtual environment ^(.venv^) and installing requirements.txt...
    echo ^(This only runs once and may take a minute.^)
    echo.
    if not exist ".venv\Scripts\python.exe" (
        "%PYTHON%" -m venv .venv
        if errorlevel 1 (
            echo ERROR: Could not create .venv.
            pause
            exit /b 1
        )
    )
    set "PYTHON=.venv\Scripts\python.exe"
    "!PYTHON!" -m pip install --upgrade pip
    "!PYTHON!" -m pip install -r requirements.txt
    if errorlevel 1 (
        echo ERROR: Failed to install dependencies from requirements.txt.
        pause
        exit /b 1
    )
    echo.
    echo Environment ready.
)

echo Starting BAPTA using: %PYTHON%
"%PYTHON%" app.py --port %PORT%
set "STATUS=%errorlevel%"
if not "%STATUS%"=="0" (
    echo.
    echo BAPTA exited with code %STATUS%.
    pause
)
exit /b %STATUS%
