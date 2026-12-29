unit Settings;

// {$DEFINE DEBUG_SETTINGS_RECOMPUTE_DYNAMIC_DIRECTORIES}

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  IniFiles,
  SysTools,
  FSTools;

const
  // DreamSDK Application GUID (coming from "dreamsdk.iss", i.e., DreamSDK Setup)
  DREAMSDK_APPLICATION_ID = '{df847892-5d85-4ffa-8603-e71750d81602}';

  // Name of main configuration file for DreamSDK
  SETTINGS_FILE_NAME = 'dreamsdk.conf';

  // Dreamcast Tool
  DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE_MINIMAL_ALLOWED = 300;
  DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE_ALTERNATE_ALLOWED = 115200;

  DREAMCAST_TOOL_DEFAULT_KIND = 0;
  DREAMCAST_TOOL_DEFAULT_ATTACH_CONSOLE_FILESERVER = True;
  DREAMCAST_TOOL_DEFAULT_CLEAR_SCREEN_BEFORE_DOWNLOAD = True;
  DREAMCAST_TOOL_DEFAULT_INTERNET_PROTOCOL_ADDRESS = '000.000.000.000';
  DREAMCAST_TOOL_DEFAULT_MEDIA_ACCESS_CONTROL_ENABLED = False;
  DREAMCAST_TOOL_DEFAULT_MEDIA_ACCESS_CONTROL_ADDRESS = '00-00-00-00-00-00';
  DREAMCAST_TOOL_DEFAULT_SERIAL_DUMB_TERMINAL = False;
  DREAMCAST_TOOL_DEFAULT_SERIAL_EXTERNAL_CLOCK = False;
  DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE = DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE_ALTERNATE_ALLOWED;
  DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE_ALTERNATE = False;
  DREAMCAST_TOOL_DEFAULT_SERIAL_PORT = 1;
  DREAMCAST_TOOL_DEFAULT_CUSTOM_EXECUTABLE = '';
  DREAMCAST_TOOL_DEFAULT_CUSTOM_ARGUMENTS = '';

type  
  TDreamcastToolKind = (
    dtkUndefined,
    dtkSerial,
    dtkInternetProtocol,
    dtkCustom
  );

  TDreamcastSoftwareDevelopmentSettings = class;

  { TDreamcastSoftwareDevelopmentSettingsDreamcastTool }
  TDreamcastSoftwareDevelopmentSettingsDreamcastTool = class(TObject)
  private
    fAttachConsoleFileserver: Boolean;
    fClearScreenBeforeDownload: Boolean;
    fCustomArguments: string;
    fCustomExecutable: TFileName;
    fDreamcastToolKind: TDreamcastToolKind;
    fInternetProtocolAddress: string;
    fMediaAccessControlAddress: string;
    fMediaAccessControlEnabled: Boolean;
    fHostMediaAccessControlAddress: string;
    fSerialDumbTerminal: Boolean;
    fSerialExternalClock: Boolean;
    fSerialBaudrate: Integer;
    fSerialBaudrateAlternate: Boolean;
    fSerialPort: Integer;
    function IsAlternateBaudrateAllowed: Boolean;
  protected
    procedure LoadConfiguration(IniFile: TIniFile);
    procedure SaveConfiguration(IniFile: TIniFile);
  public
    property Kind: TDreamcastToolKind
      read fDreamcastToolKind write fDreamcastToolKind;
    property AttachConsoleFileserver: Boolean
      read fAttachConsoleFileserver write fAttachConsoleFileserver;
    property ClearScreenBeforeDownload: Boolean
      read fClearScreenBeforeDownload write fClearScreenBeforeDownload;
    property SerialPort: Integer
      read fSerialPort write fSerialPort;
    property SerialBaudrate: Integer
      read fSerialBaudrate write fSerialBaudrate;
    property SerialBaudrateAlternate: Boolean
      read fSerialBaudrateAlternate write fSerialBaudrateAlternate;
    property SerialBaudrateAlternateAllowed: Boolean
      read IsAlternateBaudrateAllowed;
    property SerialExternalClock: Boolean
      read fSerialExternalClock write fSerialExternalClock;
    property SerialDumbTerminal: Boolean
      read fSerialDumbTerminal write fSerialDumbTerminal;
    property InternetProtocolAddress: string
      read fInternetProtocolAddress write fInternetProtocolAddress;
    property MediaAccessControlEnabled: Boolean
      read fMediaAccessControlEnabled write fMediaAccessControlEnabled;
    property MediaAccessControlAddress: string
      read fMediaAccessControlAddress write fMediaAccessControlAddress;
    property HostMediaAccessControlAddress: string
      read fHostMediaAccessControlAddress write fHostMediaAccessControlAddress;
    property CustomExecutable: TFileName
      read fCustomExecutable write fCustomExecutable;
    property CustomArguments: string
      read fCustomArguments write fCustomArguments;
  end;

  { TDreamcastSoftwareDevelopmentSettingsRepositories }
  TDreamcastSoftwareDevelopmentSettingsRepositories = class(TObject)
  private
    fKallistiPortsURL: string;
    fKallistiURL: string;
    fDreamcastToolSerialURL: string;
    fDreamcastToolInternetProtocolURL: string;
    fKallistiRef: string;
    fKallistiPortsRef: string;
    fDreamcastToolSerialRef: string;
    fDreamcastToolInternetProtocolRef: string;
    function GetDreamcastToolInternetProtocolURL: string;
    function GetDreamcastToolSerialURL: string;
    function GetKallistiPortsURL: string;
    function GetKallistiURL: string;
  protected
    function GetURL(const FieldValue, DefaultFieldValue: string): string;
    procedure LoadConfiguration(IniFile: TIniFile);
    procedure SaveConfiguration(IniFile: TIniFile);
  public
    property KallistiURL: string
      read GetKallistiURL write fKallistiURL;
    property KallistiPortsURL: string
      read GetKallistiPortsURL write fKallistiPortsURL;
    property DreamcastToolSerialURL: string
      read GetDreamcastToolSerialURL write fDreamcastToolSerialURL;
    property DreamcastToolInternetProtocolURL: string
      read GetDreamcastToolInternetProtocolURL write fDreamcastToolInternetProtocolURL;
    // Branch/tag/commit to checkout for each repository. Empty means "use the remote default branch"
    property KallistiRef: string
      read fKallistiRef write fKallistiRef;
    property KallistiPortsRef: string
      read fKallistiPortsRef write fKallistiPortsRef;
    property DreamcastToolSerialRef: string
      read fDreamcastToolSerialRef write fDreamcastToolSerialRef;
    property DreamcastToolInternetProtocolRef: string
      read fDreamcastToolInternetProtocolRef write fDreamcastToolInternetProtocolRef;
  end;

  { TDreamcastSoftwareDevelopmentSettingsCodeBlocks }
  TDreamcastSoftwareDevelopmentSettingsCodeBlocks = class(TObject)
  private
    fMSysDirectory: TFileName;
    fAvailableUsers: TStringList;
    fConfiguredUsers: TWindowsUserAccountInformationArray;
    fExportLibraryInformation: Boolean;
    fExportLibraryInformationPath: TFileName;
    fInstalledUsers: TStringList;
    fBackupDirectory: TFileName;
    fConfigurationFileNames: TFileList;
    fAvailableConfigurationFileNames: TFileList;
    fInstallationDirectory: TFileName;
    function GetInstalled: Boolean;
    function GetRegistryFileName: TFileName;
    procedure SetBackupDirectory(AValue: TFileName);
    procedure SetExportLibraryInformation(AValue: Boolean);
{$IFDEF DISABLE_REFBASE_HOME_DIR_AUTO_OVERRIDE}
    procedure SetHomeDirectory(AValue: TFileName);
{$ENDIF}
    procedure SetInstallationDirectory(AValue: TFileName);
  protected
    fInstalled: Boolean;
    fHomeDirectory: TFileName;
    procedure HandleDynamicDirectories;
  public
    constructor Create;
    destructor Destroy; override;

    procedure ClearCachedAvailableUsers;
    function LoadConfiguration(const ForceRefresh: Boolean): Boolean;
    procedure SaveConfiguration;

    // Code::Blocks Available Users on this system (i.e. users that can use C::B)
    property AvailableUsers: TStringList
      read fAvailableUsers;

    // Code::Blocks Configuration Files (e.g. 'default.conf' files)
    property ConfigurationFileNames: TFileList
      read fConfigurationFileNames;

    // Code::Blocks Installed Users (if any)
    property InstalledUsers: TStringList
      read fInstalledUsers;

    // Code::Blocks Installation Directory
    property InstallationDirectory: TFileName
      read fInstallationDirectory
      write SetInstallationDirectory;

    // Backup Directory for Code::Blocks files (in DreamSDK tree)
    property BackupDirectory: TFileName
      read fBackupDirectory
      write SetBackupDirectory;

    // DreamSDK Configuration File
    property RegistryFileName: TFileName
      read GetRegistryFileName;

    // Used for C::B plugin
    property ExportLibraryInformation: Boolean
      read fExportLibraryInformation
      write SetExportLibraryInformation;

    // Used for C::B plugin
    property ExportLibraryInformationPath: TFileName
      read fExportLibraryInformationPath;

    // DreamSDK Home
    property HomeDirectory: TFileName
      read fHomeDirectory
{$IFDEF DISABLE_REFBASE_HOME_DIR_AUTO_OVERRIDE}
      write SetHomeDirectory
{$ENDIF};

    property MSysDirectory: TFileName
      read fMSysDirectory;

    (* This is equals to True if the patch for C::B has been installed.
       This property is overriden to False if the installation is now invalid.
       This could happens for example if the patch has been installed and C::B
       has been uninstalled after the patch installation. *)
    property Installed: Boolean
      read GetInstalled;

    (* This is equals to True if ther patch for C::B has been installed in the past.
       This property is not overriden. *)
    property MarkedAsInstalled: Boolean
      read fInstalled;
  end;

  { TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher }
  TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher = class(
    TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  )
  private
    procedure InitializeCodeBlocksInstallationDirectory;
    procedure InitializeDefaults(const AutoLoad: Boolean);
    procedure WriteRegistry;
  public
    constructor Create; overload;
    constructor Create(const AutoLoad: Boolean); overload;
    procedure Assign(
      ASource: TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher);
    procedure Save(const AInstalled: Boolean);
    function Refresh: Boolean;
  end;

  { TDreamcastSoftwareDevelopmentSettings }
  TDreamcastSoftwareDevelopmentSettings = class(TObject)
  private
    fAutoCheckForUpdates: Boolean;
    fAutoCheckForUpdatesLastCheckDate: TDateTime;
    fConfigurationFileName: TFileName;
    fInstallPath: TFileName;
    fProgressWindowAutoClose: Boolean;
    fRepositories: TDreamcastSoftwareDevelopmentSettingsRepositories;
    fUseMinTTY: Boolean;
    fDreamcastTool: TDreamcastSoftwareDevelopmentSettingsDreamcastTool;
    fWindowsTerminalProfileGuid: string;
    fWindowsTerminalProfileGuidGenerated: Boolean;
  protected
    function GetConfigurationFileName: TFileName;
  public
    constructor Create;
    destructor Destroy; override;

    function LoadConfiguration: Boolean;
    procedure SaveConfiguration;

    property AutoCheckForUpdates: Boolean read fAutoCheckForUpdates
      write fAutoCheckForUpdates;
    property AutoCheckForUpdatesLastCheckDate: TDateTime read
      fAutoCheckForUpdatesLastCheckDate write fAutoCheckForUpdatesLastCheckDate;
    property DreamcastTool: TDreamcastSoftwareDevelopmentSettingsDreamcastTool read
      fDreamcastTool;
    property FileName: TFileName read GetConfigurationFileName;
    property InstallPath: TFileName read fInstallPath;
    property UseMinTTY: Boolean read fUseMinTTY write fUseMinTTY;
    property ProgressWindowAutoClose: Boolean read fProgressWindowAutoClose
      write fProgressWindowAutoClose;
    property Repositories: TDreamcastSoftwareDevelopmentSettingsRepositories
      read fRepositories;
    property WindowsTerminalProfileGuid: string
      read fWindowsTerminalProfileGuid;
  end;

function GetDefaultCodeBlocksBackupDirectory: TFileName;

function GetDefaultUrlKallisti: string;
function GetDefaultUrlKallistiPorts: string;
function GetDefaultUrlDreamcastToolSerial: string;
function GetDefaultUrlDreamcastToolInternetProtocol: string;
function GetDefaultUrlRuby: string;

function SerialPortToString(SerialPortIndex: Integer): string;

implementation

uses
  TypInfo,
{$IFDEF GUI}
  Interfaces,
  Dialogs,
{$ENDIF}
  RefBase,
  StrTools,
  Version,
  CBVerInf,
  CBTools,
  RunTools;

const
  // Code::Blocks Backup Directory (for previous install)
  DEFAULT_CODEBLOCKS_BACKUP_DIR = '%s\support\ide\codeblocks\';

  // Export Library Path for DreamSDK Wizard for Code::Blocks
  EXPORT_LIBRARY_INFORMATION_DIR = '%s\ide\codeblocks\';

  // dreamsdk.conf: sections
  CONFIG_DREAMSDK_SECTION_SETTINGS = 'Settings';
  CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL = 'DreamcastTool';
  CONFIG_DREAMSDK_SECTION_REPOSITORIES = 'Repositories';

  // ide.conf: section Global
  CONFIG_IDE_SECTION_GLOBAL = 'Global';
  CONFIG_IDE_SECTION_GLOBAL_KEY_CODEBLOCKS = 'CodeBlocks';

  // ide.conf: section Code::Blocks
  CONFIG_IDE_SECTION_CODEBLOCKS = 'CodeBlocks';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_EXPORT_LIBRARY_INFORMATION_ENABLED = 'ExportLibraryInformation';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_EXPORT_LIBRARY_INFORMATION_PATH = 'ExportLibraryInformationPath';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_CONFIGURATION_FILENAMES = 'ConfigurationFileNames';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_INSTALLATION_PATH = 'InstallationPath';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_BACKUP_PATH = 'BackupPath';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_INSTALLED = 'InstalledUsers';
  CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_AVAILABLE_CACHE = 'CacheAvailableUsers';

  // Handling default repositories (mainly used while installing DreamSDK)
  REPOSITORIES_DEFAULT_FILE_NAME = 'repositories-default.conf';

type
  { TDefaultRepositoryItem }
  TDefaultRepositoryItem = class(TObject)
  private
    fPrimary: string;
    fSecondary: string;
  public
    property Primary: string read fPrimary;
    property Secondary: string read fSecondary;
  end;

  { TDefaultRepository }
  TDefaultRepository = class(TObject)
  private
    fDreamcastToolInternetProtocol: TDefaultRepositoryItem;
    fDreamcastToolSerial: TDefaultRepositoryItem;
    fKallisti: TDefaultRepositoryItem;
    fKallistiPorts: TDefaultRepositoryItem;
    fRuby: TDefaultRepositoryItem;
    procedure Initialize(const AutoLoad: Boolean);
    function IsRepositoryAvailable(const Url: string): Boolean;
    function GetOptimalRepositoryUrl(Item: TDefaultRepositoryItem): string;
  protected
    function GetKallisti: string;
    function GetKallistiPorts: string;
    function GetDreamcastToolSerial: string;
    function GetDreamcastToolInternetProtocol: string;
    function GetRuby: string;
  public
    constructor Create;
    constructor Create(const AutoLoad: Boolean); overload;
    destructor Destroy; override;

    function Load(const FileName: TFileName): Boolean;
    function Load: Boolean; overload;

    property Kallisti: string read GetKallisti;
    property KallistiPorts: string read GetKallistiPorts;
    property DreamcastToolSerial: string read GetDreamcastToolSerial;
    property DreamcastToolInternetProtocol: string read GetDreamcastToolInternetProtocol;
    property Ruby: string read GetRuby;
  end;

var
  DefaultRepositoryInstance: TDefaultRepository = nil;

{$IFDEF DEBUG}
{$IFDEF DEBUG_SETTINGS_RECOMPUTE_DYNAMIC_DIRECTORIES}
resourcestring
  RecomputeDynamicDirectoriesTriggered = 'Recompute Dynamic Directories Triggered: "%s"';
{$ENDIF}
{$ENDIF}

function SerialPortToString(SerialPortIndex: Integer): string;
begin
  Result := Format('COM%d', [SerialPortIndex]);
end;

function GetDefaultCodeBlocksBackupDirectory: TFileName;
begin
  Result := Format(DEFAULT_CODEBLOCKS_BACKUP_DIR, [
      '%' + GetBaseEnvironmentVariableName + '%']);
end;

(* The default repositories are loaded on first use (and not in the
   initialization section), as they rely on the DreamSDK home directory, which
   may be set after this unit is loaded (see SetBaseInstallationHomeDirectory). *)
function DefaultRepository: TDefaultRepository;
begin
  if not Assigned(DefaultRepositoryInstance) then
    DefaultRepositoryInstance := TDefaultRepository.Create;
  Result := DefaultRepositoryInstance;
end;

function GetDefaultUrlKallisti: string;
begin
  Result := DefaultRepository.Kallisti;
end;

function GetDefaultUrlKallistiPorts: string;
begin
  Result := DefaultRepository.KallistiPorts;
end;

function GetDefaultUrlDreamcastToolSerial: string;
begin
  Result := DefaultRepository.DreamcastToolSerial;
end;

function GetDefaultUrlDreamcastToolInternetProtocol: string;
begin
  Result := DefaultRepository.DreamcastToolInternetProtocol;
end;

function GetDefaultUrlRuby: string;
begin
  Result := DefaultRepository.Ruby;
end;

{ TDefaultRepository }

constructor TDefaultRepository.Create;
begin
  Initialize(True);
end;

constructor TDefaultRepository.Create(const AutoLoad: Boolean);
begin
  Initialize(AutoLoad);
end;

destructor TDefaultRepository.Destroy;
begin
  fRuby.Free;
  fDreamcastToolInternetProtocol.Free;
  fDreamcastToolSerial.Free;
  fKallistiPorts.Free;
  fKallisti.Free;

  inherited Destroy;
end;

procedure TDefaultRepository.Initialize(const AutoLoad: Boolean);
begin
  fKallisti := TDefaultRepositoryItem.Create;
  fKallistiPorts := TDefaultRepositoryItem.Create;
  fDreamcastToolSerial := TDefaultRepositoryItem.Create;
  fDreamcastToolInternetProtocol := TDefaultRepositoryItem.Create;
  fRuby := TDefaultRepositoryItem.Create;

  if AutoLoad then
    Load;
end;

function TDefaultRepository.IsRepositoryAvailable(const Url: string): Boolean;

  function ExtractHostFromUrl(const Url: string): string;
  begin
    Result := ExtractStr('://', '/', Url);
    if IsEmpty(Result) then
      Result := Right('://', Url);
  end;

  function IsHostReachable(const Host: string): Boolean;
  const
    HOSTS_STATUS_FILE_NAME = 'hosts-status.conf';
    GIT_VALID_KEYWORD = #$09'HEAD'#$0D#$0A;
    GIT_CHECK_CMD = 'where git > nul 2>&1 && git ls-remote "%s"';

  type
    THostReachableStatus = (hrsNotReachable, hrsReachable, hrsUndefined);

  var
    Buffer: string;
    ProcessExitCode: Integer;
    HostsStatusFile: TIniFile;
    HostReachableStatus: THostReachableStatus;

  begin
    Result := False;
    Buffer := Default(string);
    ProcessExitCode := Default(Integer);

    HostsStatusFile := TIniFile.Create(GetConfigurationDirectory + HOSTS_STATUS_FILE_NAME);
    try
      HostReachableStatus := THostReachableStatus(
        HostsStatusFile.ReadInteger('Status', Host, Integer(hrsUndefined))
      );

      if (HostReachableStatus = hrsUndefined) then
      begin
        if RunSingleCommand(Format(GIT_CHECK_CMD, [Url]), Buffer, ProcessExitCode) then
          if (ProcessExitCode = 0) then
            Result := IsInString(GIT_VALID_KEYWORD, Buffer);
        HostsStatusFile.WriteBool('Status', Host, Result);
      end
      else
        Result := (HostReachableStatus = hrsReachable);
    finally
      HostsStatusFile.Free;
    end;
  end;

var
  Host: string;

begin
  Host := ExtractHostFromUrl(Url);
  Result := IsHostReachable(Host);
end;

function TDefaultRepository.GetOptimalRepositoryUrl(
  Item: TDefaultRepositoryItem): string;
begin
  Result := EmptyStr;
  if Assigned(Item) then
  begin
    Result := Item.Primary;
    if not IsRepositoryAvailable(Result) then
      Result := Item.Secondary;
  end;
end;

function TDefaultRepository.GetKallisti: string;
begin
  Result := GetOptimalRepositoryUrl(fKallisti);
end;

function TDefaultRepository.GetKallistiPorts: string;
begin
  Result := GetOptimalRepositoryUrl(fKallistiPorts);
end;

function TDefaultRepository.GetDreamcastToolSerial: string;
begin
  Result := GetOptimalRepositoryUrl(fDreamcastToolSerial);
end;

function TDefaultRepository.GetDreamcastToolInternetProtocol: string;
begin
  Result := GetOptimalRepositoryUrl(fDreamcastToolInternetProtocol);
end;

function TDefaultRepository.GetRuby: string;
begin
  Result := GetOptimalRepositoryUrl(fRuby);
end;

function TDefaultRepository.Load(const FileName: TFileName): Boolean;
var
  IniFile: TIniFile;

begin
  Result := False;
  if FileExists(FileName) then
  begin
    IniFile := TIniFile.Create(FileName);
    try
      fKallisti.fPrimary := IniFile.ReadString('Kallisti', 'Primary', EmptyStr);
      fKallisti.fSecondary := IniFile.ReadString('Kallisti', 'Secondary', EmptyStr);

      fKallistiPorts.fPrimary := IniFile.ReadString('KallistiPorts', 'Primary', EmptyStr);
      fKallistiPorts.fSecondary := IniFile.ReadString('KallistiPorts', 'Secondary', EmptyStr);

      fDreamcastToolSerial.fPrimary := IniFile.ReadString('DreamcastToolSerial', 'Primary', EmptyStr);
      fDreamcastToolSerial.fSecondary := IniFile.ReadString('DreamcastToolSerial', 'Secondary', EmptyStr);

      fDreamcastToolInternetProtocol.fPrimary := IniFile.ReadString('DreamcastToolInternetProtocol', 'Primary', EmptyStr);
      fDreamcastToolInternetProtocol.fSecondary := IniFile.ReadString('DreamcastToolInternetProtocol', 'Secondary', EmptyStr);

      fRuby.fPrimary := IniFile.ReadString('Ruby', 'Primary', EmptyStr);
      fRuby.fSecondary := IniFile.ReadString('Ruby', 'Secondary', EmptyStr);

      Result := True;
    finally
      IniFile.Free;
    end;
  end;
end;

function TDefaultRepository.Load: Boolean;
begin
  Result := Load(GetConfigurationDirectory + REPOSITORIES_DEFAULT_FILE_NAME);
end;

{ TDreamcastSoftwareDevelopmentSettingsRepositories }

function TDreamcastSoftwareDevelopmentSettingsRepositories.GetDreamcastToolInternetProtocolURL: string;
begin
  Result := GetURL(fDreamcastToolInternetProtocolURL, GetDefaultUrlDreamcastToolInternetProtocol);
end;

function TDreamcastSoftwareDevelopmentSettingsRepositories.GetDreamcastToolSerialURL: string;
begin
  Result := GetURL(fDreamcastToolSerialURL, GetDefaultUrlDreamcastToolSerial);
end;

function TDreamcastSoftwareDevelopmentSettingsRepositories.GetKallistiPortsURL: string;
begin
  Result := GetURL(fKallistiPortsURL, GetDefaultUrlKallistiPorts);
end;

function TDreamcastSoftwareDevelopmentSettingsRepositories.GetKallistiURL: string;
begin
  Result := GetURL(fKallistiURL, GetDefaultUrlKallisti);
end;

function TDreamcastSoftwareDevelopmentSettingsRepositories.GetURL(
  const FieldValue, DefaultFieldValue: string): string;
begin
  Result := FieldValue;
  if IsEmpty(FieldValue) then
    Result := DefaultFieldValue;
end;

procedure TDreamcastSoftwareDevelopmentSettingsRepositories.LoadConfiguration(
  IniFile: TIniFile);

  // Older builds could store a git error message as the ref (e.g.,
  // "fatal: No such ref: HEAD"): discard it so the ref is detected again
  function ReadRef(const Key: string): string;
  begin
    Result := Trim(IniFile.ReadString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
      Key, EmptyStr));
    if Pos('fatal:', LowerCase(Result)) > 0 then
      Result := EmptyStr;
  end;

begin
  // Empty URL means "use the default URL" (see GetURL)
  fKallistiURL := IniFile.ReadString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'KallistiURL', EmptyStr);
  fKallistiPortsURL := IniFile.ReadString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'KallistiPortsURL', EmptyStr);
  fDreamcastToolSerialURL := IniFile.ReadString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'DreamcastToolSerialURL', EmptyStr);
  fDreamcastToolInternetProtocolURL := IniFile.ReadString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'DreamcastToolInternetProtocolURL', EmptyStr);

  fKallistiRef := ReadRef('KallistiRef');
  fKallistiPortsRef := ReadRef('KallistiPortsRef');
  fDreamcastToolSerialRef := ReadRef('DreamcastToolSerialRef');
  fDreamcastToolInternetProtocolRef := ReadRef('DreamcastToolInternetProtocolRef');
end;

procedure TDreamcastSoftwareDevelopmentSettingsRepositories.SaveConfiguration(
  IniFile: TIniFile);
begin
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'KallistiURL', fKallistiURL);
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'KallistiPortsURL', fKallistiPortsURL);
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'DreamcastToolSerialURL', fDreamcastToolSerialURL);
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'DreamcastToolInternetProtocolURL', fDreamcastToolInternetProtocolURL);

  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'KallistiRef', fKallistiRef);
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'KallistiPortsRef', fKallistiPortsRef);
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'DreamcastToolSerialRef', fDreamcastToolSerialRef);
  IniFile.WriteString(CONFIG_DREAMSDK_SECTION_REPOSITORIES,
    'DreamcastToolInternetProtocolRef', fDreamcastToolInternetProtocolRef);
end;

{ TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher }

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher
  .InitializeCodeBlocksInstallationDirectory;
begin
  InstallationDirectory := GetCodeBlocksDefaultInstallationDirectory;
end;

// Define this to debug this procedure
// {$DEFINE DEBUG_INITIALIZE_DEFAULTS}
procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher
  .InitializeDefaults(const AutoLoad: Boolean);
begin
  // Code::Blocks Installation Directory
  InitializeCodeBlocksInstallationDirectory;

  // Code::Blocks Configuration Files
  GetCodeBlocksAvailableConfigurationFileNames(fConfiguredUsers,
    ConfigurationFileNames);
  fAvailableConfigurationFileNames.Assign(ConfigurationFileNames);

  // Code::Blocks Backup and Export Directories
  HandleDynamicDirectories;

  if AutoLoad then
    LoadConfiguration(False);
end;

constructor TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher.Create;
begin
  inherited Create;
  InitializeDefaults(True);
end;

constructor TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher.Create(
  const AutoLoad: Boolean);
begin
  inherited Create;
  InitializeDefaults(AutoLoad);
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher.Assign(
  ASource: TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher);
begin
  fAvailableConfigurationFileNames.Assign(ASource.fAvailableConfigurationFileNames);
  fAvailableUsers.Assign(ASource.AvailableUsers);
  fBackupDirectory := ASource.BackupDirectory;
  fConfigurationFileNames.Assign(ASource.ConfigurationFileNames);
  fExportLibraryInformation := ASource.ExportLibraryInformation;
  fExportLibraryInformationPath := ASource.ExportLibraryInformationPath;
  fHomeDirectory := ASource.HomeDirectory;
  fInstallationDirectory := ASource.InstallationDirectory;
  HandleDynamicDirectories;
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher.Save(
  const AInstalled: Boolean);

  procedure SetInstalledUsers;
  var
    i: Integer;
    UserName: string;

  begin
    fInstalledUsers.Clear;
    if Installed then
      for i := 0 to ConfigurationFileNames.Count - 1 do
      begin
        UserName := fConfiguredUsers[i].FriendlyName;
        fInstalledUsers.Add(UserName);
      end;
  end;

begin
  fInstalled := AInstalled;
  ExportLibraryInformation := AInstalled;

  if AInstalled then
    SetInstalledUsers
  else
  begin
    fExportLibraryInformationPath := EmptyStr;
    fBackupDirectory := EmptyStr;
    fConfigurationFileNames.Clear;
    fInstalledUsers.Clear;
    InitializeCodeBlocksInstallationDirectory;
  end;

  WriteRegistry;
end;

function TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher.Refresh: Boolean;
begin
  LoadConfiguration(True);
  if not Installed then
    InitializeCodeBlocksInstallationDirectory;
  WriteRegistry;
  Result := LoadConfiguration(True);
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocksPatcher.WriteRegistry;
begin
  SaveConfiguration;
end;

{ TDreamcastSoftwareDevelopmentSettingsCodeBlocks }

function TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  .GetRegistryFileName: TFileName;
const
  IDE_CONFIGURATION_FILE = 'ide.conf';

begin
  Result := IncludeTrailingPathDelimiter(HomeDirectory)
    + GetConfigurationPartialPath + IDE_CONFIGURATION_FILE;
{$IFDEF DEBUG}
  DebugLog('Settings Code::Blocks GetRegistryFileName: "' + Result + '"');
{$ENDIF}
end;

function TDreamcastSoftwareDevelopmentSettingsCodeBlocks.GetInstalled: Boolean;
begin
  Result := fInstalled and DirectoryExists(InstallationDirectory)
    and (GetCodeBlocksVersion(InstallationDirectory) <> cbvUndefined);
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  .SetBackupDirectory(AValue: TFileName);
begin
  if (fBackupDirectory <> AValue) then
    fBackupDirectory := IncludeTrailingPathDelimiter(
      ParseInputFileSystemObject(AValue));
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  .SetExportLibraryInformation(AValue: Boolean);
begin
  if (fExportLibraryInformation <> AValue) then
    fExportLibraryInformation := AValue;

  if fExportLibraryInformation then
  begin
    if not DirectoryExists(ExportLibraryInformationPath) then
      ForceDirectories(ExportLibraryInformationPath);
    SetDirectoryRights(ExportLibraryInformationPath, GetEveryoneName,
      ACL_RIGHT_FULL);
  end;
end;

{$IFDEF DISABLE_REFBASE_HOME_DIR_AUTO_OVERRIDE}

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  .SetHomeDirectory(AValue: TFileName);
begin
  if fHomeDirectory <> AValue then
  begin
    fHomeDirectory := AValue;
    SetBaseInstallationHomeDirectory(fHomeDirectory);
    HandleDynamicDirectories;
  end;
end;

{$ENDIF}

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  .SetInstallationDirectory(AValue: TFileName);
begin
  if fInstallationDirectory <> AValue then
  begin
    fInstallationDirectory := IncludeTrailingPathDelimiter(
      ParseInputFileSystemObject(AValue));
  end;
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks.HandleDynamicDirectories;
begin
  BackupDirectory := Format(DEFAULT_CODEBLOCKS_BACKUP_DIR, [HomeDirectory]);
  fExportLibraryInformationPath := Format(EXPORT_LIBRARY_INFORMATION_DIR, [
    ExcludeTrailingPathDelimiter(GetConfigurationDirectory)]);
  fHomeDirectory := ExcludeTrailingPathDelimiter(fHomeDirectory);
  fMSysDirectory := ExcludeTrailingPathDelimiter(GetMSysBaseDirectory(fHomeDirectory));

{$IFDEF DEBUG}
  DebugLog('Settings Code::Blocks HandleDynamicDirectories: "'
    + fExportLibraryInformationPath + '"');
{$ENDIF}
end;

constructor TDreamcastSoftwareDevelopmentSettingsCodeBlocks.Create;
begin
  fConfigurationFileNames := TFileList.Create;
  fAvailableConfigurationFileNames := TFileList.Create;
  fAvailableUsers := TStringList.Create;
  fInstalledUsers := TStringList.Create;
  fHomeDirectory := GetBaseInstallationHomeDirectory;
  HandleDynamicDirectories;
end;

destructor TDreamcastSoftwareDevelopmentSettingsCodeBlocks.Destroy;
begin
  fAvailableConfigurationFileNames.Free;
  fInstalledUsers.Free;
  fAvailableUsers.Free;
  fConfigurationFileNames.Free;
  inherited Destroy;
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks.ClearCachedAvailableUsers;
var
  IniFile: TIniFile; // ide.conf

begin
  IniFile := TIniFile.Create(RegistryFileName);
  try
    IniFile.DeleteKey(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_AVAILABLE_CACHE);
  finally
    IniFile.Free;
  end;
end;

function TDreamcastSoftwareDevelopmentSettingsCodeBlocks
  .LoadConfiguration(const ForceRefresh: Boolean): Boolean;
var
  i: Integer;
  BufferAvailableUsers: TWindowsUserAccountInformationArray;
  IniFile: TIniFile; // ide.conf
  Temp: string;
  RecomputeDynamicDirectories: Boolean;

  procedure CheckIfRecomputeDynamicDirectories(const Directory: TFileName);
{$IF DEFINED(DEBUG) AND DEFINED(DEBUG_SETTINGS_RECOMPUTE_DYNAMIC_DIRECTORIES)}
  var
    MessageRecomputeDynamicDirectoriesTriggered: string;
{$ENDIF}
  begin
    RecomputeDynamicDirectories := RecomputeDynamicDirectories
      or IsEmpty(Directory) or (not DirectoryExists(Directory));

{$IF DEFINED(DEBUG) AND DEFINED(DEBUG_SETTINGS_RECOMPUTE_DYNAMIC_DIRECTORIES)}
    if RecomputeDynamicDirectories then
    begin
      MessageRecomputeDynamicDirectoriesTriggered := Format(
        RecomputeDynamicDirectoriesTriggered, [Directory]);
{$IFDEF GUI}
      MsgBoxDlg(0, sWarning, PChar(MessageRecomputeDynamicDirectoriesTriggered),
        mtWarning, [mbOk]);
{$ELSE}
      DebugLog(MessageRecomputeDynamicDirectoriesTriggered);
{$ENDIF}
    end;
{$ENDIF}
  end;

begin
  Result := FileExists(RegistryFileName);
  RecomputeDynamicDirectories := False;

{$IFDEF DEBUG}
  DebugLog('LoadConfiguration: ' + BoolToStr(Result));
  DebugLog('  RegistryFileName: ' + RegistryFileName);
{$ENDIF}

  if Result then
  begin
    IniFile := TIniFile.Create(GetRegistryFileName);
    try
      // Global C::B flag to know if patcher was installed
      fInstalled := IniFile.ReadBool(CONFIG_IDE_SECTION_GLOBAL,
        CONFIG_IDE_SECTION_GLOBAL_KEY_CODEBLOCKS, fInstalled);

      // Export Library Information
      fExportLibraryInformation := IniFile.ReadBool(CONFIG_IDE_SECTION_CODEBLOCKS,
        CONFIG_IDE_SECTION_CODEBLOCKS_KEY_EXPORT_LIBRARY_INFORMATION_ENABLED,
          ExportLibraryInformation);

      // Export Library Information Path
      fExportLibraryInformationPath := IniFile.ReadString(
        CONFIG_IDE_SECTION_CODEBLOCKS,
        CONFIG_IDE_SECTION_CODEBLOCKS_KEY_EXPORT_LIBRARY_INFORMATION_PATH,
        ExportLibraryInformationPath);
      CheckIfRecomputeDynamicDirectories(fExportLibraryInformationPath);

      // Installation Directory
      InstallationDirectory :=
        IniFile.ReadString(CONFIG_IDE_SECTION_CODEBLOCKS,
          CONFIG_IDE_SECTION_CODEBLOCKS_KEY_INSTALLATION_PATH,
            InstallationDirectory);

      // Backup Directory
      BackupDirectory :=
        IniFile.ReadString(CONFIG_IDE_SECTION_CODEBLOCKS,
          CONFIG_IDE_SECTION_CODEBLOCKS_KEY_BACKUP_PATH, BackupDirectory);
      CheckIfRecomputeDynamicDirectories(BackupDirectory);

      // Users Installed
      Temp := IniFile.ReadString(CONFIG_IDE_SECTION_CODEBLOCKS,
        CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_INSTALLED, EmptyStr);
      if not IsEmpty(Temp) then
       StringToStringList(Temp, ArraySeparator, InstalledUsers);

      // Configuration File Names
      Temp := IniFile.ReadString(CONFIG_IDE_SECTION_CODEBLOCKS,
        CONFIG_IDE_SECTION_CODEBLOCKS_KEY_CONFIGURATION_FILENAMES, EmptyStr);
      if not IsEmpty(Temp) then
        ConfigurationFileNames.SetItems(Temp, ArraySeparator);

      (* Available Users
         This is stored in the "conf" file as this requires elevated process to
         be able to retrieve this system-wide. But we have the possibility to
         overload this. *)
{$IFDEF DEBUG}
      DebugLog('*** C::B LoadConfiguration Available Users ***');
{$ENDIF}
      AvailableUsers.Clear;
      if not ForceRefresh then
      begin
{$IFDEF DEBUG}
        DebugLog(Format('  Read From: "%s"', [
          CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_AVAILABLE_CACHE
        ]));
{$ENDIF}
        Temp := IniFile.ReadString(CONFIG_IDE_SECTION_CODEBLOCKS,
          CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_AVAILABLE_CACHE, EmptyStr);
        if not IsEmpty(Temp) then
          StringToStringList(Temp, ArraySeparator, AvailableUsers);
      end;
      if (AvailableUsers.Count = 0) then
      begin
{$IFDEF DEBUG}
        DebugLog('  Calling GetCodeBlocksAvailableUsers...');
{$ENDIF}
        GetCodeBlocksAvailableUsers(BufferAvailableUsers);
        for i := Low(BufferAvailableUsers) to High(BufferAvailableUsers) do
          AvailableUsers.Add(BufferAvailableUsers[i].FriendlyName);
{$IFDEF DEBUG}
        DebugLog(Format('  Number of profiles: %d', [
          Length(BufferAvailableUsers)
        ]));
{$ENDIF}
      end;

      // Recompute directories if empty or not exists
      if RecomputeDynamicDirectories then
      begin
{$IFDEF DEBUG}
        DebugLog('* RecomputeDynamicDirectories after LoadConfiguration');
{$ENDIF}
        HandleDynamicDirectories;
      end;
    finally
      IniFile.Free;
    end;
  end;
end;

procedure TDreamcastSoftwareDevelopmentSettingsCodeBlocks.SaveConfiguration;
var
  IniFile: TIniFile; // ide.conf

  procedure WriteString(const Section, Key, Value: string);
  begin
    if not IsEmpty(Value) then
      IniFile.WriteString(Section, Key, Value)
    else
      IniFile.DeleteKey(Section, Key);
  end;

begin
  IniFile := TIniFile.Create(RegistryFileName);
  try
    // Global C::B
    IniFile.WriteBool(CONFIG_IDE_SECTION_GLOBAL,
      CONFIG_IDE_SECTION_GLOBAL_KEY_CODEBLOCKS, Installed);

    // Settings for C::B
    IniFile.WriteBool(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_EXPORT_LIBRARY_INFORMATION_ENABLED,
        ExportLibraryInformation);

    WriteString(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_EXPORT_LIBRARY_INFORMATION_PATH,
        ExportLibraryInformationPath);

    WriteString(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_INSTALLATION_PATH,
        InstallationDirectory);

    WriteString(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_BACKUP_PATH,
        BackupDirectory);

    WriteString(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_CONFIGURATION_FILENAMES,
        ConfigurationFileNames.GetItems(ArraySeparator));

    WriteString(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_INSTALLED,
        StringListToString(InstalledUsers, ArraySeparator));

    // Available Users: Write in cache to avoid UAC issues
{$IFDEF DEBUG}
    DebugLog(Format('SaveConfiguration: AvailableUsers profiles count: %d', [
      AvailableUsers.Count
    ]));
{$ENDIF}
    WriteString(CONFIG_IDE_SECTION_CODEBLOCKS,
      CONFIG_IDE_SECTION_CODEBLOCKS_KEY_USERS_AVAILABLE_CACHE,
        StringListToString(AvailableUsers, ArraySeparator));
  finally
    IniFile.Free;
  end;
end;

{ TDreamcastSoftwareDevelopmentSettingsDreamcastTool }

function TDreamcastSoftwareDevelopmentSettingsDreamcastTool.IsAlternateBaudrateAllowed: Boolean;
begin
  Result := (SerialBaudrate >= DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE_ALTERNATE_ALLOWED);
end;

procedure TDreamcastSoftwareDevelopmentSettingsDreamcastTool.LoadConfiguration(
  IniFile: TIniFile);
begin
  fDreamcastToolKind := TDreamcastToolKind(IniFile.ReadInteger(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'Kind',
    DREAMCAST_TOOL_DEFAULT_KIND
  ));
  fAttachConsoleFileserver := IniFile.ReadBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'AttachConsoleFileserver',
    DREAMCAST_TOOL_DEFAULT_ATTACH_CONSOLE_FILESERVER
  );
  fClearScreenBeforeDownload := IniFile.ReadBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'ClearScreenBeforeDownload',
    DREAMCAST_TOOL_DEFAULT_CLEAR_SCREEN_BEFORE_DOWNLOAD
  );
  fInternetProtocolAddress := IniFile.ReadString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'InternetProtocolAddress',
    DREAMCAST_TOOL_DEFAULT_INTERNET_PROTOCOL_ADDRESS
  );
  fMediaAccessControlEnabled := IniFile.ReadBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'MediaAccessControlEnabled',
    DREAMCAST_TOOL_DEFAULT_MEDIA_ACCESS_CONTROL_ENABLED
  );
  fMediaAccessControlAddress := IniFile.ReadString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'MediaAccessControlAddress',
    DREAMCAST_TOOL_DEFAULT_MEDIA_ACCESS_CONTROL_ADDRESS
  );
  fHostMediaAccessControlAddress := IniFile.ReadString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'HostMediaAccessControlAddress',
    DREAMCAST_TOOL_DEFAULT_MEDIA_ACCESS_CONTROL_ADDRESS
  );
  fSerialDumbTerminal := IniFile.ReadBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialDumbTerminal',
    DREAMCAST_TOOL_DEFAULT_SERIAL_DUMB_TERMINAL
  );
  fSerialExternalClock := IniFile.ReadBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialExternalClock',
    DREAMCAST_TOOL_DEFAULT_SERIAL_EXTERNAL_CLOCK
  );
  fSerialBaudrate := IniFile.ReadInteger(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialBaudrate',
    DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE
  );
  fSerialBaudrateAlternate := IniFile.ReadBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialBaudrateAlternate',
    DREAMCAST_TOOL_DEFAULT_SERIAL_BAUDRATE_ALTERNATE
  );
  fSerialPort := IniFile.ReadInteger(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialPort',
    DREAMCAST_TOOL_DEFAULT_SERIAL_PORT
  );
  fCustomExecutable := IniFile.ReadString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'CustomExecutable',
    DREAMCAST_TOOL_DEFAULT_CUSTOM_EXECUTABLE
  );
  fCustomArguments := IniFile.ReadString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'CustomArguments',
    DREAMCAST_TOOL_DEFAULT_CUSTOM_ARGUMENTS
  );
end;

procedure TDreamcastSoftwareDevelopmentSettingsDreamcastTool.SaveConfiguration(
  IniFile: TIniFile);
begin
  IniFile.WriteInteger(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'Kind',
    Integer(fDreamcastToolKind)
  );
  IniFile.WriteBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'AttachConsoleFileserver',
    fAttachConsoleFileserver
  );
  IniFile.WriteBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'ClearScreenBeforeDownload',
    fClearScreenBeforeDownload
  );
  IniFile.WriteString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'InternetProtocolAddress',
    fInternetProtocolAddress
  );
  IniFile.WriteBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'MediaAccessControlEnabled',
    fMediaAccessControlEnabled
  );
  IniFile.WriteString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'MediaAccessControlAddress',
    fMediaAccessControlAddress
  );
  IniFile.WriteString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'HostMediaAccessControlAddress',
    fHostMediaAccessControlAddress
  );
  IniFile.WriteBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialDumbTerminal',
    fSerialDumbTerminal
  );
  IniFile.WriteBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialExternalClock',
    fSerialExternalClock
  );
  IniFile.WriteInteger(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialBaudrate',
    Integer(fSerialBaudrate)
  );
  IniFile.WriteBool(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialBaudrateAlternate',
    fSerialBaudrateAlternate
  );
  IniFile.WriteInteger(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'SerialPort',
    Integer(fSerialPort)
  );
  IniFile.WriteString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'CustomExecutable',
    fCustomExecutable
  );
  IniFile.WriteString(
    CONFIG_DREAMSDK_SECTION_DREAMCAST_TOOL,
    'CustomArguments',
    fCustomArguments
  );
end;

{ TDreamcastSoftwareDevelopmentSettings }

const
  SETTINGS_FILE_ACCESS_RETRY_COUNT = 20;
  SETTINGS_FILE_ACCESS_RETRY_DELAY = 50; // ms

// The settings file may be accessed by several DreamSDK processes at the same
// time (e.g., "kosports status installed & kosports status available &"), so
// it's always read with full sharing, and access is retried if another process
// is holding it.
function LoadSettingsFileStream(const FileName: TFileName): TMemoryStream;
var
  i: Integer;
  FileStream: TFileStream;

begin
  Result := TMemoryStream.Create;
  if not FileExists(FileName) then
    Exit;

  for i := 1 to SETTINGS_FILE_ACCESS_RETRY_COUNT do
    try
      Result.Clear;
      FileStream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
      try
        Result.CopyFrom(FileStream, 0);
      finally
        FileStream.Free;
      end;
      Break;
    except
      on EFOpenError do
      begin
        if i = SETTINGS_FILE_ACCESS_RETRY_COUNT then
        begin
          Result.Free;
          raise;
        end;
        Sleep(SETTINGS_FILE_ACCESS_RETRY_DELAY);
      end;
    end;

  Result.Position := 0;
end;

// The settings file is only rewritten if its content has really changed.
procedure SaveSettingsFileStream(const FileName: TFileName;
  Stream: TMemoryStream);
var
  i: Integer;
  CurrentStream: TMemoryStream;
  FileStream: TFileStream;

begin
  CurrentStream := LoadSettingsFileStream(FileName);
  try
    if (CurrentStream.Size = Stream.Size)
      and CompareMem(CurrentStream.Memory, Stream.Memory, Stream.Size) then
      Exit;
  finally
    CurrentStream.Free;
  end;

  ForceDirectories(ExtractFilePath(FileName));
  for i := 1 to SETTINGS_FILE_ACCESS_RETRY_COUNT do
    try
      FileStream := TFileStream.Create(FileName, fmCreate);
      try
        FileStream.CopyFrom(Stream, 0);
      finally
        FileStream.Free;
      end;
      Break;
    except
      on EFCreateError do
      begin
        if i = SETTINGS_FILE_ACCESS_RETRY_COUNT then
          raise;
        Sleep(SETTINGS_FILE_ACCESS_RETRY_DELAY);
      end;
    end;
end;

function TDreamcastSoftwareDevelopmentSettings.GetConfigurationFileName: TFileName;
begin
  if (fConfigurationFileName = '') then
   begin
     fConfigurationFileName := GetConfigurationDirectory + SETTINGS_FILE_NAME;
{$IFDEF DEBUG}
     if not FileExists(fConfigurationFileName) then
       fConfigurationFileName := GetApplicationPath + SETTINGS_FILE_NAME;
{$ENDIF}
   end;
   Result := fConfigurationFileName;
end;

constructor TDreamcastSoftwareDevelopmentSettings.Create;
begin
  fRepositories := TDreamcastSoftwareDevelopmentSettingsRepositories.Create;
  fDreamcastTool := TDreamcastSoftwareDevelopmentSettingsDreamcastTool.Create;
end;

destructor TDreamcastSoftwareDevelopmentSettings.Destroy;
begin
  // If DreamSDK was not found, there is no valid location to save the file into
  if fWindowsTerminalProfileGuidGenerated
    and (GetBaseEnvironmentFoundationKind <> efkUndefined) then
     SaveConfiguration;
  fRepositories.Free;
  fDreamcastTool.Free;
  inherited Destroy;
end;

function TDreamcastSoftwareDevelopmentSettings.LoadConfiguration: Boolean;
var
  Stream: TMemoryStream;
  IniFile: TIniFile;
  DefaultInstallationPath: TFileName;
  RealGuid: TGUID;

begin
  Result := FileExists(FileName);
  Stream := LoadSettingsFileStream(FileName);
  IniFile := TIniFile.Create(Stream, [ifoStripQuotes]);
  try
    // Settings
    DefaultInstallationPath := GetBaseInstallationHomeDirectory;
    fInstallPath := IncludeTrailingPathDelimiter(
      IniFile.ReadString(
        CONFIG_DREAMSDK_SECTION_SETTINGS,
        'InstallPath',
        DefaultInstallationPath
      )
    );

    // Fail-safe check
    // This part will be removed at some point.
    if (not SameText(fInstallPath, GetBaseInstallationHomeDirectory)) then
    begin
{$IFDEF DEBUG}
      DebugLog('*** ERROR: Incorrect InstallPath detected...');
{$ENDIF}
      fInstallPath := GetBaseInstallationHomeDirectory;
    end;

    fAutoCheckForUpdates := IniFile.ReadBool(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'AutoCheckForUpdates',
      True
    );
    fAutoCheckForUpdatesLastCheckDate := IniFile.ReadDateTime(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'AutoCheckForUpdatesLastCheckDate',
      MinDateTime
    );

    fUseMintty := IniFile.ReadBool(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'UseMinTTY',
      True // Use MinTTY by default (much better)
    );

    fProgressWindowAutoClose := IniFile.ReadBool(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'ProgressWindowAutoClose',
      True
    );

    // Handle GUID for Windows Terminal
    fWindowsTerminalProfileGuidGenerated := False;
    fWindowsTerminalProfileGuid := IniFile.ReadString(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'WindowsTerminalProfileGuid',
      EmptyStr
    );
    if not TryStringToGUID(fWindowsTerminalProfileGuid, RealGuid) then
    begin
      fWindowsTerminalProfileGuid := LowerCase(DREAMSDK_APPLICATION_ID);
      fWindowsTerminalProfileGuidGenerated := True;
    end;

    DreamcastTool.LoadConfiguration(IniFile);
    Repositories.LoadConfiguration(IniFile);

    Result := True;
  finally
    IniFile.Free;
    Stream.Free;
  end;
end;

procedure TDreamcastSoftwareDevelopmentSettings.SaveConfiguration;
var
  Stream: TMemoryStream;
  IniFile: TIniFile;

begin
  Stream := LoadSettingsFileStream(FileName);
  IniFile := TIniFile.Create(Stream, [ifoStripQuotes]);
  try
    IniFile.CacheUpdates := True;

    // Settings
    IniFile.WriteString(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'InstallPath',
      fInstallPath
    );
    IniFile.WriteBool(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'AutoCheckForUpdates',
      fAutoCheckForUpdates
    );
    IniFile.WriteDateTime(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'AutoCheckForUpdatesLastCheckDate',
      fAutoCheckForUpdatesLastCheckDate
    );
    IniFile.WriteBool(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'UseMinTTY',
      fUseMintty
    );
    IniFile.WriteBool(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'ProgressWindowAutoClose',
      fProgressWindowAutoClose
    );
    IniFile.WriteString(
      CONFIG_DREAMSDK_SECTION_SETTINGS,
      'WindowsTerminalProfileGuid',
      fWindowsTerminalProfileGuid
    );

    DreamcastTool.SaveConfiguration(IniFile);
    Repositories.SaveConfiguration(IniFile);

    IniFile.UpdateFile;
    SaveSettingsFileStream(FileName, Stream);
  finally
    IniFile.Free;
    Stream.Free;
  end;
end;

finalization
  DefaultRepositoryInstance.Free;

end.

