@echo off
setlocal

set "SCRIPT_DIR=%~dp0"
set "PS_SCRIPT=%SCRIPT_DIR%windows.ps1"

if not exist "%PS_SCRIPT%" (
    echo ERROR: Could not find "%PS_SCRIPT%".
    exit /b 1
)

powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%PS_SCRIPT%" %*
set "EXIT_CODE=%ERRORLEVEL%"

if not "%EXIT_CODE%"=="0" (
    echo.
    echo Celestial R failed with exit code %EXIT_CODE%.
    setlocal EnableDelayedExpansion
    set "CMDLINE=!cmdcmdline!"
    echo "!CMDLINE:"=!" | find /i "/c" >nul 2>&1
    if not errorlevel 1 pause
    endlocal
)

exit /b %EXIT_CODE%
