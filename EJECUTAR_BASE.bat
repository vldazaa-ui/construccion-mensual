@echo off
chcp 65001 >nul
cd /d "%~dp0"
echo Ejecutando la base mensual de construccion...
where Rscript >nul 2>nul
if errorlevel 1 (
  echo No encuentro Rscript. Instale R o agregue su carpeta bin al PATH de Windows.
  pause
  exit /b 1
)
Rscript --encoding=UTF-8 "%~dp0ejecutar_base.R"
echo.
echo Terminado. El resumen queda en la carpeta salidas\base_FECHA\resumen_ejecucion.txt
pause
