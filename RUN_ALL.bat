@echo off
setlocal
cd /d "%~dp0"
Rscript.exe RUN_ALL.R
if errorlevel 1 (
  echo.
  echo PIPELINE STOPPED. Read the latest folder under C:\Users\tonyk\Desktop\work\gemi\mvsk_v18_RUN_LOGS
  pause
  exit /b 1
)
echo.
echo PIPELINE COMPLETE.
pause
