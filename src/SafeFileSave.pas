unit SafeFileSave;

{$I DBDesigner4.inc}

interface

// Free without Commit discards the incomplete file.
type
  TAtomicTextFile = class
  private
    FFileName, FTempName: string;
    FHandle: THandle;
    {$IFDEF UNIX}
    FPermissions: Integer;
    {$ENDIF}
  public
    constructor Create(const FileName: string);
    destructor Destroy; override;
    procedure Write(const Text: string);
    procedure WriteLn(const Text: string);
    procedure Commit;
  end;

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ELSE}Windows,{$ENDIF}
  SysUtils, LazFileUtils;

constructor TAtomicTextFile.Create(const FileName: string);
var
  ID: TGUID;
  TempName: string;
  {$IFDEF UNIX}
  Info: Stat;
  Mode, Depth: Integer;
  LinkTarget: string;
  {$ENDIF}
begin
  inherited Create;
  FHandle:=feInvalidHandle;
  FFileName:=FileName;
  {$IFDEF UNIX}
  // Let the kernel resolve ".." through symlinked directories. ReadAllLinks
  // collapses it lexically, which can select a different file.
  for Depth:=1 to 40 do
  begin
    LinkTarget:=fpReadLink(FFileName);
    if LinkTarget='' then Break;
    if LinkTarget[1]<>'/' then
      LinkTarget:=Copy(FFileName, 1, LastDelimiter('/', FFileName))+LinkTarget;
    FFileName:=LinkTarget;
  end;
  {$ELSE}
  if FileIsSymlink(FileName) then
    FFileName:=ReadAllLinks(FileName, True);
  {$ENDIF}

  if CreateGUID(ID) <> 0 then
    raise EInOutError.CreateFmt('Cannot create a temporary name for "%s"', [FileName]);
  TempName:=ExtractFilePath(FFileName)+'.dbd-'+GUIDToString(ID)+'.tmp';

  {$IFDEF UNIX}
  Mode:=&666; // Use the normal umask for a new file.
  FPermissions:=-1;
  // Reject unresolved links, including cycles, before replacing anything.
  if fpLStat(FFileName, Info) = 0 then
  begin
    // A writable directory alone must not grant permission to overwrite a file.
    if not fpS_ISREG(Info.st_mode) or (fpAccess(FFileName, W_OK) <> 0) then
      raise EInOutError.CreateFmt('Cannot overwrite "%s"', [FileName]);
    FPermissions:=Info.st_mode and &777;
    Mode:=&600;
  end
  else if (fpGetErrNo <> ESysENOENT) or (FFileName <> FileName) then
    RaiseLastOSError;
  FHandle:=fpOpen(TempName, O_WRONLY or O_CREAT or O_EXCL, Mode);
  {$ELSE}
  FHandle:=CreateFileW(PWideChar(UTF8Decode(TempName)), GENERIC_WRITE, 0,
    nil, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  {$ENDIF}
  if FHandle = feInvalidHandle then
    RaiseLastOSError;
  FTempName:=TempName;
end;

destructor TAtomicTextFile.Destroy;
begin
  if FHandle <> feInvalidHandle then
    FileClose(FHandle);
  if FTempName <> '' then
    DeleteFile(FTempName);
  inherited Destroy;
end;

procedure TAtomicTextFile.Write(const Text: string);
begin
  if (Text <> '') and (FileWrite(FHandle, Text[1], Length(Text)) <> Length(Text)) then
    raise EInOutError.CreateFmt('Error writing "%s"', [FFileName]);
end;

procedure TAtomicTextFile.WriteLn(const Text: string);
begin
  Write(Text+LineEnding);
end;

procedure TAtomicTextFile.Commit;
var
  Handle: THandle;
begin
  Handle:=FHandle;
  FHandle:=feInvalidHandle;
  {$IFDEF UNIX}
  if fpClose(Handle) <> 0 then
    RaiseLastOSError;
  if (FPermissions >= 0) and (fpChmod(FTempName, FPermissions) <> 0) then
    RaiseLastOSError;
  if not RenameFile(FTempName, FFileName) then
    RaiseLastOSError;
  {$ELSE}
  if not CloseHandle(Handle) then
    RaiseLastOSError;
  if not MoveFileExW(PWideChar(UTF8Decode(FTempName)), PWideChar(UTF8Decode(FFileName)),
    MOVEFILE_REPLACE_EXISTING) then
    RaiseLastOSError;
  {$ENDIF}
  FTempName:='';
end;

end.
