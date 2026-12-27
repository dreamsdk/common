@echo off
rem Builds the DreamSDK Debug Log Client, which is embedded in every program
rem compiled with both DEBUG and GUI defined (see "dbglog.rc" and "dbglog.pas").
rem This is executed by Lazarus before compiling these programs in Debug mode.
rem Nothing is done if the client is already there: delete it to force a rebuild.
rem Usage: build-client.cmd <lazarus_dir>
setlocal

set "BASE_DIR=%~dp0"
set "CLIENT_FILE=%BASE_DIR%bin\dreamsdk-dbglog-client.exe"
if exist "%CLIENT_FILE%" exit /b 0

set "LAZBUILD=%~1\lazbuild.exe"
if not exist "%LAZBUILD%" goto err_lazbuild

echo Building Debug Log Client...
"%LAZBUILD%" "%BASE_DIR%src\dreamsdk-dbglog-client.lpi" --build-mode="Release" --quiet
if errorlevel 1 goto err_build
if not exist "%CLIENT_FILE%" goto err_build
exit /b 0

:err_lazbuild
echo Error: Lazarus Build (lazbuild) was not found: "%LAZBUILD%"
exit /b 1

:err_build
echo Error: Unable to build the Debug Log Client.
exit /b 1
