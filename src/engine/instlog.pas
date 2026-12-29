unit InstLog;

(*
  Post-install log file, i.e. "C:\DreamSDK\support\postinst.log".

  This log is always written, as nobody can start again an installation that
  failed on somebody else's computer: it must be enough to understand the issue.

  Every line is written to the disk right away, so the log is usable even if the
  process is killed. A failure while writing the log (e.g., disk full) is never
  reported as an error, as this must not break the installation itself.

  The log is meant to be shared (e.g., on Discord): the Windows user name and
  the credentials found in the URLs are hidden.
*)

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  SyncObjs,
  ProgLine;

type
  { TInstallLog }
  TInstallLog = class(TObject)
  private
    fCurrentStep: string;
    fErrorLines: TStringList;
    fFailedSteps: TStringList;
    fFileName: TFileName;
    fLock: TCriticalSection;
    fProgressLineParser: TProgressLineParser;
    fStream: TFileStream;
    fUserProfileDirectory: string;
    fUserProfileDirectoryReverse: string;
    fUserProfileDirectoryUnix: string;
    fUserName: string;
    function GetFailedStep: string;
    function HidePersonalData(const Text: string): string;
    function IsErrorLine(const Line: string): Boolean;
    procedure OpenFile;
    procedure WriteRaw(const Text: string);
  public
    constructor Create(const AFileName: TFileName);
    destructor Destroy; override;

    (* Add a line with the current time. *)
    procedure WriteLine(const Text: string);

    (* Add a "Name: Value" line. *)
    procedure WriteValue(const Name, Value: string);

    (* Add a line from the output of a command. The intermediate progress lines
       (e.g., Git) are skipped. *)
    procedure WriteOutput(const Line: string);

    (* Remember an error, so it's repeated in the summary. *)
    procedure AddErrorLine(const Line: string);

    procedure WriteHeader;
    procedure WriteSummary(const Success, Aborted: Boolean);

    (* All the lines that follow belong to this step. *)
    procedure BeginStep(const StepName: string);

    (* Mark the current step as failed. *)
    procedure FailStep;

    (* First step that failed, as the next ones are often just consequences of
       that one; empty if there is no failure. *)
    property FailedStep: string read GetFailedStep;

    property FileName: TFileName read fFileName;
  end;

function GetPostInstallLogFileName: TFileName;

implementation

uses
  Registry,
  RefBase,
  SysTools,
  StrTools,
  FSTools,
  Version;

const
  SUPPORT_DIRECTORY = 'support';
  POST_INSTALL_LOG_FILE = 'postinst.log';
  SEPARATOR_LENGTH = 80;
  MAX_ERROR_LINES = 20;

function GetPostInstallLogFileName: TFileName;
begin
  Result := GetBaseInstallationHomeDirectory + SUPPORT_DIRECTORY
    + DirectorySeparator + POST_INSTALL_LOG_FILE;
end;

(* The version reported by the Windows API depends on the manifest of the
   running program (i.e., DreamSDK Setup), so the registry is used instead.
   Note: ProductName is "Windows 10" on Windows 11, but the build is right. *)
function GetWindowsVersion: string;
const
  KEY_WOW64_64KEY = $0100;
  CURRENT_VERSION_KEY = 'SOFTWARE\Microsoft\Windows NT\CurrentVersion';

var
  Registry: TRegistry;
  Architecture: string;

  function ReadValue(const Name: string): string;
  begin
    Result := EmptyStr;
    if Registry.ValueExists(Name) then
      case Registry.GetDataType(Name) of
        rdInteger:
          Result := IntToStr(Registry.ReadInteger(Name));
        rdString, rdExpandString:
          Result := Registry.ReadString(Name);
      end;
  end;

begin
  Result := EmptyStr;
  Architecture := '32-bit';
  if IsWindows64 then
    Architecture := '64-bit';

  Registry := TRegistry.Create(KEY_READ or KEY_WOW64_64KEY);
  try
    Registry.RootKey := HKEY_LOCAL_MACHINE;
    if Registry.OpenKeyReadOnly(CURRENT_VERSION_KEY) then
      Result := Format('%s %s (build %s.%s, %s)', [
        ReadValue('ProductName'),
        ReadValue('DisplayVersion'),
        ReadValue('CurrentBuild'),
        ReadValue('UBR'),
        Architecture
      ]);
  finally
    Registry.Free;
  end;
end;

function GetFreeDiskSpace(const Directory: TFileName): string;
const
  MEGABYTE = 1024 * 1024;

var
  FreeSpace: Int64;

begin
  Result := 'unknown';
  if (Length(Directory) > 1) and (Directory[2] = DriveSeparator) then
  begin
    // 1 is "A:", 3 is "C:"...
    FreeSpace := DiskFree(Ord(UpCase(Directory[1])) - Ord('A') + 1);
    if FreeSpace >= 0 then
      Result := Format('%d MB', [FreeSpace div MEGABYTE]);
  end;
end;

{ TInstallLog }

constructor TInstallLog.Create(const AFileName: TFileName);
begin
  fFileName := AFileName;
  fCurrentStep := EmptyStr;
  fLock := TCriticalSection.Create;
  fErrorLines := TStringList.Create;
  fFailedSteps := TStringList.Create;
  fProgressLineParser := TProgressLineParser.Create;

  fUserName := GetEnvironmentVariable('USERNAME');
  fUserProfileDirectory := ExcludeTrailingPathDelimiter(
    GetEnvironmentVariable('USERPROFILE'));
  fUserProfileDirectoryReverse := StringReplace(fUserProfileDirectory,
    DirectorySeparator, '/', [rfReplaceAll]);
  fUserProfileDirectoryUnix := SystemToUnixPath(fUserProfileDirectory);

  OpenFile;
end;

destructor TInstallLog.Destroy;
begin
  fStream.Free;
  fProgressLineParser.Free;
  fFailedSteps.Free;
  fErrorLines.Free;
  fLock.Free;
  inherited Destroy;
end;

(* The file is never cleared here, as DreamSDK Setup may have written something
   in it before falling back to DreamSDK Manager. *)
procedure TInstallLog.OpenFile;
begin
  fStream := nil;
  try
    ForceDirectories(ExtractFileDir(FileName));
    if FileExists(FileName) then
    begin
      fStream := TFileStream.Create(FileName, fmOpenWrite or fmShareDenyWrite);
      fStream.Seek(0, soEnd);
    end
    else
      fStream := TFileStream.Create(FileName, fmCreate or fmShareDenyWrite);
  except
    FreeAndNil(fStream);
  end;
end;

function TInstallLog.GetFailedStep: string;
begin
  Result := EmptyStr;
  if fFailedSteps.Count > 0 then
    Result := fFailedSteps[0];
end;

function TInstallLog.HidePersonalData(const Text: string): string;
const
  USER_PROFILE_VARIABLE = '%USERPROFILE%';
  USER_NAME_VARIABLE = '%USERNAME%';
  URL_SCHEME_SEPARATOR = '://';

  procedure Hide(const Value, Replacement: string);
  begin
    if not IsEmpty(Value) then
      Result := StringReplace(Result, Value, Replacement,
        [rfReplaceAll, rfIgnoreCase]);
  end;

  // e.g., "https://user:token@github.com/" to "https://***@github.com/"
  procedure HideCredentials;
  var
    i,
    StartIndex: Integer;

  begin
    StartIndex := Pos(URL_SCHEME_SEPARATOR, Result);
    while StartIndex > 0 do
    begin
      Inc(StartIndex, Length(URL_SCHEME_SEPARATOR));
      i := StartIndex;
      while (i <= Length(Result))
        and (not (Result[i] in ['/', '@', ' ', '"', ''''])) do
        Inc(i);
      if (i <= Length(Result)) and (Result[i] = '@') then
        Result := Copy(Result, 1, StartIndex - 1) + '***'
          + Copy(Result, i, Length(Result));
      StartIndex := Pos(URL_SCHEME_SEPARATOR, Result, StartIndex);
    end;
  end;

begin
  Result := Text;
  Hide(fUserProfileDirectory, USER_PROFILE_VARIABLE);
  Hide(fUserProfileDirectoryReverse, USER_PROFILE_VARIABLE);
  Hide(fUserProfileDirectoryUnix, USER_PROFILE_VARIABLE);
  if not IsEmpty(fUserName) then
  begin
    Hide('/home/' + fUserName, '/home/' + USER_NAME_VARIABLE);
    Hide('\home\' + fUserName, '\home\' + USER_NAME_VARIABLE);
  end;
  HideCredentials;
end;

procedure TInstallLog.WriteRaw(const Text: string);
var
  Buffer: string;

begin
  fLock.Acquire;
  try
    if Assigned(fStream) then
      try
        Buffer := HidePersonalData(TrimRight(Text)) + sLineBreak;
        fStream.WriteBuffer(Buffer[1], Length(Buffer));
      except
        // Nothing more can be written (e.g., disk full)
        FreeAndNil(fStream);
      end;
  finally
    fLock.Release;
  end;
end;

procedure TInstallLog.WriteLine(const Text: string);
begin
  WriteRaw(Format('[%s] %s', [FormatDateTime('hh:nn:ss', Now), Text]));
end;

procedure TInstallLog.WriteValue(const Name, Value: string);
begin
  WriteRaw(Format('%s: %s', [Name, Value]));
end;

(* This is only used for the summary, so a wrong guess is harmless. *)
function TInstallLog.IsErrorLine(const Line: string): Boolean;
const
  ERROR_KEYWORDS: array[0..5] of string = (
    'error:',
    'fatal:',
    '*** ',
    'command not found',
    'permission denied',
    'no space left'
  );

var
  i: Integer;
  LowerCaseLine: string;

begin
  Result := False;
  LowerCaseLine := LowerCase(Line);
  for i := Low(ERROR_KEYWORDS) to High(ERROR_KEYWORDS) do
    if IsInString(ERROR_KEYWORDS[i], LowerCaseLine) then
      Exit(True);
end;

procedure TInstallLog.WriteOutput(const Line: string);
const
  COMPLETED = 100;

var
  Position: Integer;

begin
  if fProgressLineParser.Parse(Line, Position) or (Position = COMPLETED)
    or (Position = PROGRESS_POSITION_UNCHANGED) then
      WriteRaw('  ' + Line);
  if IsErrorLine(Line) then
    AddErrorLine(Line);
end;

procedure TInstallLog.AddErrorLine(const Line: string);
begin
  if fErrorLines.Count < MAX_ERROR_LINES then
    fErrorLines.Add(Format('[%s] %s', [fCurrentStep, Trim(Line)]));
end;

procedure TInstallLog.WriteHeader;
var
  WindowsVersion,
  Directory: string;

begin
  WindowsVersion := 'unknown';
  try
    WindowsVersion := GetWindowsVersion;
  except
    // Not needed in that case
  end;
  Directory := GetBaseInstallationHomeDirectory;

  WriteRaw(StringOfChar('=', SEPARATOR_LENGTH));
  WriteValue('Post-install log', FormatDateTime('yyyy-mm-dd hh:nn:ss', Now));
  WriteValue('Windows', WindowsVersion);
  WriteValue('Directory', Directory);
  WriteValue('Free disk space', GetFreeDiskSpace(Directory));
  WriteValue('Windows PATH', GetEnvironmentVariable('PATH'));
end;

procedure TInstallLog.WriteSummary(const Success, Aborted: Boolean);
var
  i: Integer;
  ResultText: string;

begin
  ResultText := 'FAILED';
  if Aborted then
    ResultText := 'ABORTED'
  else if Success then
    ResultText := 'SUCCEEDED';

  WriteRaw(StringOfChar('=', SEPARATOR_LENGTH));
  WriteLine('Result: ' + ResultText);

  if fFailedSteps.Count > 0 then
  begin
    WriteRaw('Failed steps (the first one is usually the cause of the others):');
    for i := 0 to fFailedSteps.Count - 1 do
      WriteRaw('  ' + fFailedSteps[i]);
  end;

  if (not Success) and (fErrorLines.Count > 0) then
  begin
    WriteRaw('Error lines:');
    for i := 0 to fErrorLines.Count - 1 do
      WriteRaw('  ' + fErrorLines[i]);
  end;
end;

procedure TInstallLog.BeginStep(const StepName: string);
begin
  fCurrentStep := StepName;

  // e.g., "Building KallistiOS library..."
  while EndsWith('.', fCurrentStep) do
    SetLength(fCurrentStep, Length(fCurrentStep) - 1);

  WriteRaw(StringOfChar('-', SEPARATOR_LENGTH));
  WriteLine('Step: ' + fCurrentStep);
end;

procedure TInstallLog.FailStep;
begin
  if fFailedSteps.IndexOf(fCurrentStep) = -1 then
  begin
    fFailedSteps.Add(fCurrentStep);
    WriteLine('Step failed: ' + fCurrentStep);
  end;
end;

end.
