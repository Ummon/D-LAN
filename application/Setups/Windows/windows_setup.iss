[code]

#define BundleDir "setup_bundle"

#define AppName "D-LAN"
#define ExePath BundleDir + "/D-LAN.Core.exe"
#define Version GetStringFileInfo(ExePath, 'ProductVersion')
#define VersionTag GetStringFileInfo(ExePath, 'VersionTag')
#define BuildTime GetStringFileInfo(ExePath, 'BuildTime')

[Setup]
AppName={#AppName}
AppVersion={#Version} {#VersionTag} - {#BuildTime}

AppPublisher=Greg Burri
AppPublisherURL=https://www.d-lan.net

SetupIconFile=../../Common/resources/icon.ico
DefaultDirName={commonpf}/{#AppName}
DefaultGroupName={#AppName}
UninstallDisplayIcon={app}/D-LAN.Core.exe
Compression=lzma2
SolidCompression=yes
OutputDir=Installations
OutputBaseFilename={#AppName}-{#Version}{#VersionTag}-{#BuildTime}-Setup
ArchitecturesInstallIn64BitMode=x64compatible
ArchitecturesAllowed=x64compatible

[InstallDelete]
; Installed by the previous versions. Qt would prefer its OpenSSL backend to the Schannel one.
Type: files; Name: "{app}/tls/qopensslbackend.dll"
Type: files; Name: "{app}/libssl-3-x64.dll"
Type: files; Name: "{app}/libcrypto-3-x64.dll"

[Files]
Source: "{#BundleDir}/*"; DestDir: "{app}"; Flags: comparetimestamp recursesubdirs createallsubdirs

[Icons]
; 'AppUserModelID' must match the one set by the GUI, see 'setAppUserModelID()' in 'GUI/main.cpp'.
Name: "{group}\D-LAN"; Filename: "{app}/D-LAN.GUI.exe"; WorkingDir: "{app}"; AppUserModelID: "GregBurri.D-LAN.GUI"

[Languages]
; Name has to be coded as ISO-639 (two letters).
Name: "en"; MessagesFile: "compiler:Default.isl,../../translations/d_lan.en.isl"
Name: "fr"; MessagesFile: "compiler:Languages/French.isl,../../translations/d_lan.fr.isl"
Name: "de"; MessagesFile: "compiler:Languages/German.isl,../../translations/d_lan.de.isl"
Name: "it"; MessagesFile: "compiler:Languages/Italian.isl,../../translations/d_lan.it.isl"
Name: "ru"; MessagesFile: "compiler:Languages/Russian.isl,../../translations/d_lan.ru.isl"
Name: "ja"; MessagesFile: "compiler:Languages/Japanese.isl,../../translations/d_lan.ja.isl"
Name: "es"; MessagesFile: "compiler:Languages/Spanish.isl,../../translations/d_lan.es.isl"
Name: "ko"; MessagesFile: "compiler:Languages/Korean.isl,../../translations/d_lan.ko.isl"
Name: "zh"; MessagesFile: "compiler:Languages/ChineseSimplified.isl,../../translations/d_lan.zh.isl"
Name: "pt"; MessagesFile: "compiler:Languages/BrazilianPortuguese.isl,../../translations/d_lan.pt.isl"
Name: "ar"; MessagesFile: "compiler:Languages/Arabic.isl,../../translations/d_lan.ar.isl"
; Custom languages are from https://github.com/jrsoftware/issrc/tree/main/Files/Languages/Unofficial
Name: "hi"; MessagesFile: "inno_setup_languages/Hindi.islu,../../translations/d_lan.hi.isl"
Name: "id"; MessagesFile: "inno_setup_languages/Indonesian.isl,../../translations/d_lan.id.isl"
Name: "bn"; MessagesFile: "inno_setup_languages/Bengali.islu,../../translations/d_lan.bn.isl"
Name: "ur"; MessagesFile: "inno_setup_languages/Urdu.isl,../../translations/d_lan.ur.isl"

[Tasks]
Name: "Firewall"; Description: {cm:firewallException}; MinVersion: 0,5.01.2600sp2;
Name: "ResetSettings"; Description: {cm:resetSettings}

[Run]
Filename: "{sys}/netsh.exe"; Parameters: "firewall add allowedprogram ""{app}/D-LAN.Core.exe"" ""D-LAN.Core"" ENABLE ALL"; Flags: runhidden; MinVersion: 0,5.01.2600sp2; Tasks: Firewall
Filename: "{app}/D-LAN.Core.exe"; Parameters: "--reset-settings"; Flags: RunHidden; Description: "Reset settings"; Tasks: ResetSettings
; Filename: "{app}/D-LAN.Core.exe"; Parameters: "-u --yes"; Flags: RunHidden; Description: "Uninstall the previous D-LAN service, its registered command line may be outdated"
; Filename: "{app}/D-LAN.Core.exe"; Parameters: "-i --yes --lang {language}"; Flags: RunHidden; Description: "Install the D-LAN service and define the language"
Filename: "{app}/D-LAN.Core.exe"; Parameters: "--lang {language}"; Flags: RunHidden; Description: "Define the language for the Core"
Filename: "{app}/D-LAN.GUI.exe"; Parameters: "--lang {language}"; Flags: RunHidden; Description: "Define the language for the GUI"
Filename: "{app}/D-LAN.GUI.exe"; Flags: nowait postinstall runasoriginaluser; Description: "{cm:launchDLAN}"

[UninstallRun]
Filename: {app}/D-LAN.Core.exe; Parameters: "-u --yes"; RunOnceId: "DLANUninstall";
Filename: {sys}/netsh.exe; Parameters: "firewall delete allowedprogram program=""{app}/D-LAN.Core.exe"""; Flags: runhidden; MinVersion: 0,5.01.2600sp2; Tasks: Firewall; RunOnceId: "DLANFirewallUninstall";


[code]
// Will stop the Core service.
function PrepareToInstall(var NeedsRestart: Boolean): String;
var
  ResultCode: integer;
begin
  Exec(ExpandConstant('{sys}/sc.exe'), 'stop "D-LAN Core"', '', SW_HIDE, ewWaitUntilTerminated, ResultCode);
  NeedsRestart := False;
  Result := '';
end;
