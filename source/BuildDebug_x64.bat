@echo off
call ..\work\setenv.bat

%LAZDIR%\lazbuild --build-mode=Debug FrankNStein.lpi
