; Inno Setup script for WijaiKrub (วิจัยครับ) Windows x64 Installer
#ifndef MyAppVersion
  #define MyAppVersion "0.2.0-beta.1"
#endif
; A beta is a separate app with its own AppId and folder, so it is installed beside the normal one.
#if Pos("-beta.", MyAppVersion) > 0
  #define MyAppName "WijaiKrub Beta"
  #define MyAppId "{{2A0F3C57-61B4-4E0B-A7D9-5B8C1E94D326}"
  #define MySetupIcon "WijaiKrub-beta.ico"
#else
  #define MyAppName "WijaiKrub"
  #define MyAppId "{{8F6C6C3B-9D1A-4D8E-9C35-4E2A91B4A811}"
  #define MySetupIcon "WijaiKrub.ico"
#endif

[Setup]
AppId={#MyAppId}
AppName={#MyAppName}
AppVersion={#MyAppVersion}
AppVerName={#MyAppName} {#MyAppVersion}
AppPublisher=KrubOffice
DefaultDirName={autopf}\{#MyAppName}
DefaultGroupName={#MyAppName}
DisableProgramGroupPage=yes
OutputDir=..\..\dist
OutputBaseFilename=WijaiKrub-{#MyAppVersion}-windows-x64-setup
SetupIconFile=..\..\assets\app-icon\{#MySetupIcon}
LicenseFile=..\..\USER-AGREEMENT.md
Compression=lzma2/max
SolidCompression=yes
ArchitecturesInstallIn64BitMode=x64compatible
WizardStyle=modern
PrivilegesRequiredOverridesAllowed=dialog

[Languages]
Name: "english"; MessagesFile: "compiler:Default.isl"

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"; Flags: unchecked

; Remove the program files of the version being replaced (0.1.0 also contained .NET 8). No user data is kept here.
[InstallDelete]
Type: files; Name: "{app}\*.dll"
Type: files; Name: "{app}\*.json"
Type: files; Name: "{app}\createdump.exe"
Type: filesandordirs; Name: "{app}\app"
Type: filesandordirs; Name: "{app}\R"

[Files]
Source: "..\..\build\windows-stage\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs

[Icons]
Name: "{autoprograms}\{#MyAppName}"; Filename: "{app}\WijaiKrub.exe"; IconFilename: "{app}\WijaiKrub.ico"
Name: "{autodesktop}\{#MyAppName}"; Filename: "{app}\WijaiKrub.exe"; IconFilename: "{app}\WijaiKrub.ico"; Tasks: desktopicon

[Run]
Filename: "{app}\WijaiKrub.exe"; Description: "{cm:LaunchProgram,{#MyAppName}}"; Flags: nowait postinstall skipifsilent

[Code]
// The launcher uses .NET Framework 4.8, part of Windows 10 (version 1903 and later) and Windows 11.
function InitializeSetup(): Boolean;
var
  Release: Cardinal;
begin
  Result := RegQueryDWordValue(HKLM, 'SOFTWARE\Microsoft\NET Framework Setup\NDP\v4\Full', 'Release', Release)
    and (Release >= 528040);
  if not Result then
    MsgBox('WijaiKrub needs .NET Framework 4.8. Please run Windows Update, then install WijaiKrub again.', mbCriticalError, MB_OK);
end;
