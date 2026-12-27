@echo off
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0lispm-tool.ps1" %*
exit /b %ERRORLEVEL%
