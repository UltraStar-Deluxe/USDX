@echo off
cd /d "%~dp0"
title Karaoke - servidor de anotacion
where py >nul 2>nul && (py -3 server.py) || (python server.py)
echo.
echo El servidor se cerro. Apreta una tecla para salir.
pause >nul
