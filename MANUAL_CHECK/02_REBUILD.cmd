@echo off
call "%~dp001_CHECK.cmd" rebuild
exit /b %errorlevel%
