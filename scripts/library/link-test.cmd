@echo off
rem Compiles link-test.c with Microsoft's compiler, links it with the import library, because Microsoft's linker takes no
rem DLL, and runs it. Usage, from the checkout: scripts\library\link-test.cmd ^<32 or 64^>
for /f "usebackq delims=" %%i in (`"%SystemDrive%\Program Files (x86)\Microsoft Visual Studio\Installer\vswhere.exe" -latest -products * -property installationPath`) do call "%%i\VC\Auxiliary\Build\vcvars%1.bat"
cl /nologo /W4 /WX /Isource\library /Fobuild\ /Febuild\library\link-test.exe scripts\library\link-test.c build\library\goccia-1.lib
if errorlevel 1 exit /b 1
build\library\link-test.exe
