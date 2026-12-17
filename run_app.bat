@echo off
setlocal EnableExtensions
title Disease Surveillance Analytics

rem ============================================================================
rem  Disease Surveillance Analytics - launcher for Windows
rem
rem  Double-click this file, or run it from PowerShell / Command Prompt:
rem     run_app.bat            start the web application (default)
rem     run_app.bat etl        load new report files from data\raw
rem     run_app.bat simulate   simulate next week's reports, then load them
rem     run_app.bat test       run the automated tests
rem     run_app.bat install    install or update the R packages
rem     run_app.bat reset      delete the simulated data and start again
rem ============================================================================

rem Always work from the folder that contains this file
pushd "%~dp0"

rem ---------------------------------------------------------------- find Rscript
set "RSCRIPT="
where Rscript.exe >nul 2>&1 && set "RSCRIPT=Rscript.exe"

if not defined RSCRIPT (
    for /d %%D in ("%ProgramFiles%\R\R-*") do (
        if exist "%%~D\bin\Rscript.exe" set "RSCRIPT=%%~D\bin\Rscript.exe"
    )
)
if not defined RSCRIPT (
    for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*") do (
        if exist "%%~D\bin\Rscript.exe" set "RSCRIPT=%%~D\bin\Rscript.exe"
    )
)
if not defined RSCRIPT (
    echo.
    echo [ERROR] R was not found on this computer.
    echo         Install it from https://cran.r-project.org/bin/windows/base/
    echo         then run this file again.
    echo.
    goto :fail
)
echo Using R: %RSCRIPT%

rem ------------------------------------------- find Pandoc (for the situation report)
rem RStudio ships Pandoc; R Markdown finds it through RSTUDIO_PANDOC.
if not defined RSTUDIO_PANDOC (
    where pandoc.exe >nul 2>&1
    if errorlevel 1 (
        for %%P in (
            "%ProgramFiles%\RStudio\resources\app\bin\quarto\bin\tools"
            "%ProgramFiles%\RStudio\resources\app\bin\quarto\bin\tools\x86_64"
            "%ProgramFiles%\RStudio\bin\quarto\bin\tools"
            "%ProgramFiles%\RStudio\bin\pandoc"
            "%LOCALAPPDATA%\Pandoc"
        ) do (
            if exist "%%~P\pandoc.exe" set "RSTUDIO_PANDOC=%%~P"
        )
    )
)
if defined RSTUDIO_PANDOC echo Using Pandoc: %RSTUDIO_PANDOC%

rem ---------------------------------------------------------------- choose action
set "ACTION=%~1"
if "%ACTION%"=="" set "ACTION=app"

if /i "%ACTION%"=="install"  goto :install
if /i "%ACTION%"=="etl"      goto :etl
if /i "%ACTION%"=="simulate" goto :simulate
if /i "%ACTION%"=="test"     goto :test
if /i "%ACTION%"=="reset"    goto :reset
if /i "%ACTION%"=="app"      goto :app

echo Unknown option "%ACTION%". Use: app, etl, simulate, test, install or reset.
goto :fail

rem ----------------------------------------------------------------------- actions
:install
call :packages || goto :fail
goto :done

:etl
call :packages || goto :fail
"%RSCRIPT%" scripts\run_etl.R || goto :fail
goto :done

:simulate
call :packages || goto :fail
"%RSCRIPT%" scripts\run_etl.R --simulate || goto :fail
goto :done

:test
call :packages || goto :fail
"%RSCRIPT%" tests\testthat.R || goto :fail
goto :done

:reset
echo Deleting the simulated data in data\ ...
if exist "data\surveillance.sqlite" del /q "data\surveillance.sqlite"
if exist "data\raw\*.csv" del /q "data\raw\*.csv"
if exist "data\exports\*.csv" del /q "data\exports\*.csv"
echo Done. The next start creates new simulated data.
goto :done

:app
call :packages || goto :fail
echo.
echo Starting the web application...
echo It opens in your browser at http://127.0.0.1:3838
echo The first start creates 30 weeks of simulated data (a few seconds).
echo Keep this window open while you use the app. Press Ctrl+C to stop it.
echo.
"%RSCRIPT%" -e "shiny::runApp(port = 3838, launch.browser = TRUE)"
goto :done

rem ---------------------------------------------------------------- subroutines
:packages
echo Checking R packages (the first time can take several minutes)...
"%RSCRIPT%" install.R
if errorlevel 1 (
    echo [ERROR] The R packages could not be installed. Check your internet connection.
    exit /b 1
)
exit /b 0

:fail
popd
echo.
pause
exit /b 1

:done
popd
endlocal
exit /b 0
