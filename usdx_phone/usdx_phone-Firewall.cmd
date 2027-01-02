@echo off
rem Erlaubt Telefonen im eigenen Netz die Verbindung zu usdx_phone. Nur Netzwerkprofil "Privat", nur eigenes Teilnetz.
setlocal
set "PROG=%~dp0plugins\usdx_phone\usdx_phone.exe"
if not exist "%PROG%" (
  echo usdx_phone.exe nicht gefunden. Diese Datei gehoert in den UltraStar-Ordner.
  pause
  exit /b 1
)
net session >nul 2>&1
if errorlevel 1 (
  powershell -NoProfile -Command "Start-Process -FilePath '%~f0' -Verb RunAs"
  exit /b
)
netsh advfirewall firewall delete rule name="HandyMikro (UltraStar)" >nul 2>&1
netsh advfirewall firewall delete rule name="usdx_phone (UltraStar)" >nul 2>&1
netsh advfirewall firewall add rule name="usdx_phone (UltraStar)" dir=in action=allow program="%PROG%" profile=private remoteip=localsubnet enable=yes
if errorlevel 1 (echo Regel konnte nicht angelegt werden.) else (echo Fertig. Das WLAN muss in Windows als privates Netzwerk eingestellt sein.)
pause
