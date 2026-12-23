@echo off
call ..\work\setenv.bat
cd source
if not exist lib\ (mkdir lib) else (del /Q lib\*)
echo Compiling MKConv2...
%LAZDIR%\lazbuild --build-mode=Release mkconv2.lpi

echo Compiling MAD4...
%LAZDIR%\lazbuild --build-mode=Release MAD4.lpi

echo Compiling FontBuild2...
%LAZDIR%\lazbuild --build-mode=Release FontBuild2.lpi

echo Compiling SkeletonPrep...
%LAZDIR%\lazbuild --build-mode=Release SkeletonPrep.lpi

RMDIR "lib" /S /Q
cd ..