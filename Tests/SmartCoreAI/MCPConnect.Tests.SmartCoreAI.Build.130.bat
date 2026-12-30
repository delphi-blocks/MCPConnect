@ECHO OFF

:: Delphi 13.0 Florence, the only version with SmartCore AI
@SET BDS=C:\Program Files (x86)\Embarcadero\Studio\37.0
@SET BDSINCLUDE=%BDS%\include
@SET BDSCOMMONDIR=C:\Users\Public\Documents\Embarcadero\Studio\37.0
@SET FrameworkDir=C:\Windows\Microsoft.NET\Framework\v4.0.30319
@SET FrameworkVersion=v4.5
@SET FrameworkSDKDir=
@SET PATH=%FrameworkDir%;%FrameworkSDKDir%;%BDS%\bin;%BDS%\bin64;%PATH%
@SET LANGDIR=EN
@SET PLATFORM=
@SET PlatformSDK=
::::::::::::::::::::::::::::::::

msbuild MCPConnect.Tests.SmartCoreAI.dproj /t:Make /p:config=Release /p:platform=Win32 /property:DCC_Define=CI

IF %ERRORLEVEL% NEQ 0 (
  ECHO === MCPConnect SmartCore AI Tests Failed to Compile ===
  EXIT /B 1
)

..\Bin\MCPConnect.Tests.SmartCoreAI.exe
