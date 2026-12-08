@echo off
rem run_viewer.bat - zapusk prosmotrshchika SSF dvojnym shchelchkom (Windows).
rem Ishchet Rscript.exe: peremennaya SSF_RSCRIPT, PATH, reestr (R-core), papki R-* v Program Files i LocalAppData.
rem Dlya proverki: SSF_VIEWER_NO_BROWSER=1 (ne otkryvat brauzer), SSF_VIEWER_PORT=8765, SSF_VIEWER_NO_PAUSE=1.
setlocal EnableExtensions
chcp 65001 >nul
cd /d "%~dp0"

set "RSCRIPT="
if defined SSF_RSCRIPT if exist "%SSF_RSCRIPT%" set "RSCRIPT=%SSF_RSCRIPT%"
if not defined RSCRIPT for /f "delims=" %%I in ('where Rscript.exe 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%I"
if not defined RSCRIPT call :fromreg "HKLM\SOFTWARE\R-core\R64"
if not defined RSCRIPT call :fromreg "HKLM\SOFTWARE\R-core\R"
if not defined RSCRIPT call :fromreg "HKCU\SOFTWARE\R-core\R64"
if not defined RSCRIPT call :fromreg "HKCU\SOFTWARE\R-core\R"
if not defined RSCRIPT call :fromdir "%ProgramFiles%\R"
if not defined RSCRIPT call :fromdir "%LOCALAPPDATA%\Programs\R"
if not defined RSCRIPT goto :nor

echo Найден R: "%RSCRIPT%"
"%RSCRIPT%" run_viewer.R %*
if errorlevel 1 goto :rfail
goto :end

:nor
echo.
echo ОШИБКА: не найден R (Rscript.exe).
echo Установите R с https://cran.r-project.org/bin/windows/base/
echo или укажите путь вручную, например:
echo   set SSF_RSCRIPT=C:\Program Files\R\R-4.5.1\bin\Rscript.exe
goto :fail

:rfail
echo.
echo ОШИБКА: просмотрщик завершился с ошибкой (сообщение выше).
echo Если не хватает пакетов - запустите один раз:  "%RSCRIPT%" install_packages.R
goto :fail

:fail
if not defined SSF_VIEWER_NO_PAUSE pause
endlocal
exit /b 1

:end
endlocal
exit /b 0

:fromreg
for /f "tokens=2,*" %%A in ('reg query "%~1" /v InstallPath 2^>nul ^| find "InstallPath"') do if exist "%%B\bin\Rscript.exe" set "RSCRIPT=%%B\bin\Rscript.exe"
exit /b 0

:fromdir
if not exist "%~1" exit /b 0
for /f "delims=" %%D in ('dir /b /ad /o:n "%~1\R-*" 2^>nul') do if exist "%~1\%%D\bin\Rscript.exe" set "RSCRIPT=%~1\%%D\bin\Rscript.exe"
exit /b 0
