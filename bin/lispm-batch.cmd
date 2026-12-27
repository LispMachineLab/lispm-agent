@echo off
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0lispm-batch.ps1" %*
exit /b %ERRORLEVEL%
