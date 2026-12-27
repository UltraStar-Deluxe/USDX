@echo off
cd /d "%~dp0"
title Karaoke - SIMULADOR (prueba, sin USDX)
echo Simulador de noche de karaoke: servidor de PRUEBA en el puerto 8001.
echo La noche real y USDX no se tocan. Ctrl+C para cortar.
echo.
where py >nul 2>nul && (py -3 simular_noche.py %*) || (python simular_noche.py %*)
echo.
pause
