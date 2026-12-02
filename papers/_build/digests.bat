@echo off
rem Write missing or stale paper digests unattended: _build\digest_run.py runs Claude Code headless ("claude -p") on the
rem digests\STATUS.md queue, ONE paper at a time, most load-bearing first, then refreshes STATUS.md and REVIEW.md.
rem Usage: digests.bat [cap|all]   (default all: the whole backlog, Shafer's decision of 2026-12-02; "digests.bat 20"
rem still does twenty). update.bat starts it in its own minimized window; a run that finds another one still going
rem exits at once. Reports: _build\digest_runs\<time>.md
set PYTHONIOENCODING=utf-8
set PY=py -3
if exist "C:\Python314\python.exe" set PY="C:\Python314\python.exe"
set CAP=%1
if "%CAP%"=="" set CAP=all
pushd "%~dp0_build"
%PY% digest_run.py --cap %CAP%
popd
