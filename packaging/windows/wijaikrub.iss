; Inno Setup script for WijaiKrub (วิจัยครับ) Windows x64 Installer
#ifndef MyAppVersion
  #define MyAppVersion "0.1.0"
#endif

[Setup]
AppId={{8F6C6C3B-9D1A-4D8E-9C35-4E2A91B4A811}
AppName=WijaiKrub
AppVerName=WijaiKrub {#MyAppVersion}
AppPublisher=KrubOffice
DefaultDirName={autopf}\WijaiKrub
DefaultGroupName=WijaiKrub
DisableProgramGroupPage=yes
OutputDir=..\..\dist
OutputBaseFilename=WijaiKrub-{#MyAppVersion}-windows-x64-setup
SetupIconFile=..\..\assets\app-icon\WijaiKrub.ico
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

[Files]
Source: "..\..\build\windows-stage\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs

[Icons]
Name: "{autoprograms}\WijaiKrub"; Filename: "{app}\WijaiKrub.exe"; IconFilename: "{app}\WijaiKrub.ico"
Name: "{autodesktop}\WijaiKrub"; Filename: "{app}\WijaiKrub.exe"; IconFilename: "{app}\WijaiKrub.ico"; Tasks: desktopicon

[Run]
Filename: "{app}\WijaiKrub.exe"; Description: "{cm:LaunchProgram,WijaiKrub}"; Flags: nowait postinstall skipifsilent
