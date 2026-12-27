@echo off
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0lispm-mcp.ps1" %*
exit /b %ERRORLEVEL%
