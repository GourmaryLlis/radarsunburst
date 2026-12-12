@echo off
setlocal
set "RT=%~dp0..\..\radarsunburst-checks\runtimes"
set "RS=Rscript.exe"
if exist "%RT%\R-release\bin\x64\Rscript.exe" (
  set "RS=%RT%\R-release\bin\x64\Rscript.exe"
  set "R_LIBS_USER=%RT%\library-release"
  set "LC_ALL=English_United States.utf8"
  set "LC_CTYPE=English_United States.utf8"
  set "LANG=English_United States.utf8"
)
pushd "%~dp0" || exit /b 1
"%RS%" --vanilla run.R %1
set "RESULT=%ERRORLEVEL%"
popd
if not "%RESULT%"=="0" echo Review the report and logs in MANUAL_CHECK\results. See README.md.
if not defined RADSUN_NO_OPEN pause
exit /b %RESULT%
