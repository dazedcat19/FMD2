unit ImageMagickManager;

{$mode objfpc}{$H+}
{$PACKRECORDS C}
{$z4}

interface

uses
  Classes, SysUtils, Windows, SyncObjs, Dynlibs, LazFileUtils;

const
  LOAD_WITH_ALTERED_SEARCH_PATH = $00000008;
  IM_DEFAULT_SAVE_FORMATS = 'jpg,png,gif,bmp,webp,jxl,avif';

type
  MagickBooleanType = (MagickFalse = 0, MagickTrue = 1);
  PMagickWand = Pointer;
  Size_t = NativeUInt;
  PSize_t = ^Size_t;
  PExceptionType = ^Integer;

  TMagickWandGenesis = procedure; cdecl;
  TMagickWandTerminus = procedure; cdecl;
  TNewMagickWand = function: PMagickWand; cdecl;
  TDestroyMagickWand = function(wand: PMagickWand): PMagickWand; cdecl;
  TMagickReadImageBlob = function(wand: PMagickWand; blob: Pointer; length: Size_t): MagickBooleanType; cdecl;
  TMagickGetImageBlob = function(wand: PMagickWand; length: PSize_t): PByte; cdecl;
  TMagickGetImagesBlob = function(wand: PMagickWand; length: PSize_t): PByte; cdecl;
  TMagickSetFormat = function(wand: PMagickWand; format: PAnsiChar): MagickBooleanType; cdecl;
  TMagickSetImageFormat = function(wand: PMagickWand; format: PAnsiChar): MagickBooleanType; cdecl;
  TMagickGetException = function(wand: PMagickWand; severity: PExceptionType): PAnsiChar; cdecl;
  TMagickCoalesceImages = function(wand: PMagickWand): PMagickWand; cdecl;
  TMagickRelinquishMemory = function(ptr: Pointer): Pointer; cdecl;
  TMagickSetImageCompressionQuality = function(wand: PMagickWand; quality: Size_t): MagickBooleanType; cdecl;
  TMagickSetIteratorIndex = function(wand: PMagickWand; index: Size_t): MagickBooleanType; cdecl;
  TMagickGetImageWidth = function(wand: PMagickWand): Size_t; cdecl;
  TMagickGetImageHeight = function(wand: PMagickWand): Size_t; cdecl;
  TMagickGetNumberImages = function(wand: PMagickWand): Size_t; cdecl;
  TMagickGetImageFormat = function(wand: PMagickWand): PAnsiChar; cdecl;

var
  pMagickWandGenesis: TMagickWandGenesis = nil;
  pMagickWandTerminus: TMagickWandTerminus = nil;
  pNewMagickWand: TNewMagickWand = nil;
  pDestroyMagickWand: TDestroyMagickWand = nil;
  pMagickReadImageBlob: TMagickReadImageBlob = nil;
  pMagickGetImageBlob: TMagickGetImageBlob = nil;
  pMagickGetImagesBlob: TMagickGetImagesBlob = nil;
  pMagickSetFormat: TMagickSetFormat = nil;
  pMagickSetImageFormat: TMagickSetImageFormat = nil;
  pMagickGetException: TMagickGetException = nil;
  pMagickCoalesceImages: TMagickCoalesceImages = nil;
  pMagickRelinquishMemory: TMagickRelinquishMemory = nil;
  pMagickSetImageCompressionQuality: TMagickSetImageCompressionQuality = nil;
  pMagickSetIteratorIndex: TMagickSetIteratorIndex = nil;
  pMagickGetImageWidth: TMagickGetImageWidth = nil;
  pMagickGetImageHeight: TMagickGetImageHeight = nil;
  pMagickGetNumberImages: TMagickGetNumberImages = nil;
  pMagickGetImageFormat: TMagickGetImageFormat = nil;

type
  { TImageMagickManager }
  TImageMagickManager = class
  private
    class var FInstance: TImageMagickManager;
    class var FInitialized: Boolean;
    class var FLock: TCriticalSection;

    FPathFound: Boolean;
    FEnabled: Boolean;
    FSaveAs: String;
    FQuality: Integer;
    FLastError: String;
    FParallelConversions: Integer;
    FSemaphore: THandle;

    FDllHandle: TLibHandle;
    FDependencyHandles: array of TLibHandle;
    FMagickPath: String;

    FSupportedFormats: TStringList;

    function FindMagickBinary: Boolean;
    function LoadMagickDLL: Boolean;
    procedure UnloadMagickDLL;
    constructor CreatePrivate;

    procedure SetLastError(const AMsg: String);
    procedure ApplyThreadLimit;

    function GetPathFound: Boolean;
    function GetEnabled: Boolean;
    procedure SetEnabled(AEnabled: Boolean);
    function GetSupportedFormats: TStrings;
    function GetSaveAs: String;
    procedure SetSaveAs(ASaveAs: String);
    function GetQuality: Integer;
    procedure SetQuality(AQuality: Integer);
    function GetLastError: String;
    function GetParallelConversions: Integer;
    procedure SetParallelConversions(AValue: Integer);

    function WandConvertBlob(Stream: TMemoryStream; const OutputFormat, InputFormat: String;
      Coalesce: Boolean; LocalQuality: Integer): TMemoryStream;
    function GetException(wand: PMagickWand): String;
  public
    class function Instance: TImageMagickManager;
    class procedure Initialize;
    class procedure Finalize;

    function IsFormatSupported(const Format: String): Boolean;
    function ConvertStream(Stream: TStream; const OutputFormat: String;
      Coalesce: Boolean = False; const InputFormat: String = ''): TMemoryStream;
    function ConvertFiles(const FileList: TStrings): Boolean;
    function Identify(Stream: TStream; const InputFormat: String = ''): String;

    property PathFound: Boolean read GetPathFound;
    property Enabled: Boolean read GetEnabled write SetEnabled;
    property SupportedFormats: TStrings read GetSupportedFormats;
    property SaveAs: String read GetSaveAs write SetSaveAs;
    property Quality: Integer read GetQuality write SetQuality;
    property LastError: String read GetLastError;
    property ParallelConversions: Integer read GetParallelConversions write SetParallelConversions;
  end;

resourcestring
  RS_ImageMagickPreferenceHint = 'ImageMagick has been enabled!'#13#10'The following settings have been disabled because ImageMagick has taken preference.';
  RS_ImageMagickNotFoundHint = 'Please reinstall FMD2, the ImageMagick files are missing.';

implementation

uses
  MultiLog, frmMain;

procedure IMLog(const Msg: String);
begin
  Logger.Send('ImageMagickManager: ' + Msg);
end;

{ TImageMagickManager }

class function TImageMagickManager.Instance: TImageMagickManager;
begin
  if not FInitialized then
    Initialize;
  Result := FInstance;
end;

class procedure TImageMagickManager.Initialize;
begin
  if not FInitialized then
  begin
    FLock := TCriticalSection.Create;
    FInitialized := True;
    FInstance := TImageMagickManager.CreatePrivate;
  end;
end;

class procedure TImageMagickManager.Finalize;
begin
  if FInitialized then
  begin
    if Assigned(FInstance) then
    begin
      FInstance.UnloadMagickDLL;
      if FInstance.FSemaphore <> 0 then
      begin
        CloseHandle(FInstance.FSemaphore);
        FInstance.FSemaphore := 0;
      end;
    end;
    FreeAndNil(FInstance);
    FreeAndNil(FLock);
    FInitialized := False;
  end;
end;

constructor TImageMagickManager.CreatePrivate;
begin
  inherited Create;
  FSupportedFormats := TStringList.Create;
  FSupportedFormats.CaseSensitive := False;
  FSupportedFormats.Delimiter := ',';
  FSupportedFormats.StrictDelimiter := True;
  FSupportedFormats.DelimitedText := IM_DEFAULT_SAVE_FORMATS;

  FQuality := 75;
  FParallelConversions := 1;
  FSemaphore := CreateSemaphore(nil, FParallelConversions, 32, nil);
  FDllHandle := NilHandle;

  if not FindMagickBinary then
  begin
    MainForm.gbImageMagick.Hint := RS_ImageMagickNotFoundHint;
    Logger.Send('ImageMagickManager: not found: ' + FLastError);
    Exit;
  end;

  if not LoadMagickDLL then
  begin
    MainForm.gbImageMagick.Hint := RS_ImageMagickNotFoundHint;
    Logger.Send('ImageMagickManager: failed to load DLL: ' + FLastError);
    Exit;
  end;

  FPathFound := True;
end;

function TImageMagickManager.GetPathFound: Boolean;
begin
  Result := FPathFound;
end;

function TImageMagickManager.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TImageMagickManager.SetEnabled(AEnabled: Boolean);
begin
  if AEnabled and not FPathFound then
  begin
    IMLog('Cannot be enabled: ImageMagick files were not found');
    AEnabled := False;
  end;
  FEnabled := AEnabled;
end;

function TImageMagickManager.GetSupportedFormats: TStrings;
begin
  Result := FSupportedFormats;
end;

function TImageMagickManager.GetSaveAs: String;
begin
  Result := FSaveAs;
end;

procedure TImageMagickManager.SetSaveAs(ASaveAs: String);
begin
  FSaveAs := LowerCase(ASaveAs);
  if FSaveAs = 'jpeg' then
    FSaveAs := 'jpg';
end;

function TImageMagickManager.GetQuality: Integer;
begin
  Result := FQuality;
end;

procedure TImageMagickManager.SetQuality(AQuality: Integer);
begin
  FQuality := AQuality;
end;

function TImageMagickManager.GetLastError: String;
begin
  FLock.Acquire;
  try
    Result := FLastError;
  finally
    FLock.Release;
  end;
end;

procedure TImageMagickManager.SetLastError(const AMsg: String);
begin
  FLock.Acquire;
  try
    FLastError := AMsg;
  finally
    FLock.Release;
  end;
end;

function TImageMagickManager.GetParallelConversions: Integer;
begin
  Result := FParallelConversions;
end;

procedure TImageMagickManager.SetParallelConversions(AValue: Integer);
begin
  if AValue < 1 then
    AValue := 1;
  if AValue > 32 then
    AValue := 32;
  if AValue = FParallelConversions then
    Exit;
  FParallelConversions := AValue;
  if FSemaphore <> 0 then
    CloseHandle(FSemaphore);
  FSemaphore := CreateSemaphore(nil, FParallelConversions, 32, nil);
end;

procedure TImageMagickManager.ApplyThreadLimit;
begin
  SetEnvironmentVariable('MAGICK_THREAD_LIMIT', '1');
end;

function TImageMagickManager.FindMagickBinary: Boolean;
var
  SearchPath: String;
begin
  Result := False;
  FLastError := '';

  SearchPath := ExtractFilePath(ParamStr(0)) + 'imagemagick\';
  if FileExists(SearchPath + 'CORE_RL_MagickWand_.dll') then
  begin
    FMagickPath := SearchPath;
    Result := True;
  end
  else
    FLastError := 'CORE_RL_MagickWand_.dll not found in the imagemagick folder.';
end;

function TImageMagickManager.LoadMagickDLL: Boolean;
var
  DllPath: String;
  SR: TSearchRec;
  H: TLibHandle;
  LastErr: DWORD;
begin
  Result := False;
  if FDllHandle <> NilHandle then
    Exit(True);

  DllPath := FMagickPath + 'CORE_RL_MagickWand_.dll';
  if not FileExists(DllPath) then
  begin
    FLastError := 'DLL not found: ' + DllPath;
    Exit;
  end;

  SetEnvironmentVariable('MAGICK_HOME', PChar(FMagickPath));
  SetEnvironmentVariable('MAGICK_CONFIGURE_PATH', PChar(FMagickPath));
  SetEnvironmentVariable('MAGICK_CODER_MODULE_PATH', PChar(FMagickPath + 'modules\coders'));
  ApplyThreadLimit;

  SetLength(FDependencyHandles, 0);

  if SysUtils.FindFirst(FMagickPath + 'vcruntime*.dll', faAnyFile, SR) = 0 then
  try
    repeat
      H := TLibHandle(LoadLibraryExA(PChar(FMagickPath + SR.Name), 0, LOAD_WITH_ALTERED_SEARCH_PATH));
      if H <> NilHandle then
      begin
        SetLength(FDependencyHandles, Length(FDependencyHandles) + 1);
        FDependencyHandles[High(FDependencyHandles)] := H;
      end;
    until SysUtils.FindNext(SR) <> 0;
  finally
    SysUtils.FindClose(SR);
  end;

  if SysUtils.FindFirst(FMagickPath + 'vcomp*.dll', faAnyFile, SR) = 0 then
  try
    repeat
      H := TLibHandle(LoadLibraryExA(PChar(FMagickPath + SR.Name), 0, LOAD_WITH_ALTERED_SEARCH_PATH));
      if H <> NilHandle then
      begin
        SetLength(FDependencyHandles, Length(FDependencyHandles) + 1);
        FDependencyHandles[High(FDependencyHandles)] := H;
      end;
    until SysUtils.FindNext(SR) <> 0;
  finally
    SysUtils.FindClose(SR);
  end;

  if SysUtils.FindFirst(FMagickPath + 'CORE_RL_*.dll', faAnyFile, SR) = 0 then
  try
    repeat
      if CompareText(SR.Name, 'CORE_RL_MagickWand_.dll') = 0 then
        Continue;
      H := TLibHandle(LoadLibraryExA(PChar(FMagickPath + SR.Name), 0, LOAD_WITH_ALTERED_SEARCH_PATH));
      if H <> NilHandle then
      begin
        SetLength(FDependencyHandles, Length(FDependencyHandles) + 1);
        FDependencyHandles[High(FDependencyHandles)] := H;
      end;
    until SysUtils.FindNext(SR) <> 0;
  finally
    SysUtils.FindClose(SR);
  end;

  FDllHandle := TLibHandle(LoadLibraryExA(PChar(DllPath), 0, LOAD_WITH_ALTERED_SEARCH_PATH));
  if FDllHandle = NilHandle then
  begin
    LastErr := Windows.GetLastError;
    FLastError := Format('Failed to load CORE_RL_MagickWand_.dll (WinError=%d). Path: %s',
      [LastErr, FMagickPath]);
    Exit;
  end;

  pMagickWandGenesis := TMagickWandGenesis(GetProcAddress(FDllHandle, 'MagickWandGenesis'));
  pMagickWandTerminus := TMagickWandTerminus(GetProcAddress(FDllHandle, 'MagickWandTerminus'));
  pNewMagickWand := TNewMagickWand(GetProcAddress(FDllHandle, 'NewMagickWand'));
  pDestroyMagickWand := TDestroyMagickWand(GetProcAddress(FDllHandle, 'DestroyMagickWand'));
  pMagickReadImageBlob := TMagickReadImageBlob(GetProcAddress(FDllHandle, 'MagickReadImageBlob'));
  pMagickGetImageBlob := TMagickGetImageBlob(GetProcAddress(FDllHandle, 'MagickGetImageBlob'));
  pMagickGetImagesBlob := TMagickGetImagesBlob(GetProcAddress(FDllHandle, 'MagickGetImagesBlob'));
  pMagickSetFormat := TMagickSetFormat(GetProcAddress(FDllHandle, 'MagickSetFormat'));
  pMagickSetImageFormat := TMagickSetImageFormat(GetProcAddress(FDllHandle, 'MagickSetImageFormat'));
  pMagickGetException := TMagickGetException(GetProcAddress(FDllHandle, 'MagickGetException'));
  pMagickCoalesceImages := TMagickCoalesceImages(GetProcAddress(FDllHandle, 'MagickCoalesceImages'));
  pMagickRelinquishMemory := TMagickRelinquishMemory(GetProcAddress(FDllHandle, 'MagickRelinquishMemory'));
  pMagickSetImageCompressionQuality := TMagickSetImageCompressionQuality(GetProcAddress(FDllHandle, 'MagickSetImageCompressionQuality'));
  pMagickSetIteratorIndex := TMagickSetIteratorIndex(GetProcAddress(FDllHandle, 'MagickSetIteratorIndex'));
  pMagickGetImageWidth := TMagickGetImageWidth(GetProcAddress(FDllHandle, 'MagickGetImageWidth'));
  pMagickGetImageHeight := TMagickGetImageHeight(GetProcAddress(FDllHandle, 'MagickGetImageHeight'));
  pMagickGetNumberImages := TMagickGetNumberImages(GetProcAddress(FDllHandle, 'MagickGetNumberImages'));
  pMagickGetImageFormat := TMagickGetImageFormat(GetProcAddress(FDllHandle, 'MagickGetImageFormat'));

  if not Assigned(pMagickWandGenesis) or not Assigned(pNewMagickWand) then
  begin
    FLastError := 'MagickWand entry points missing in ' + DllPath;
    Exit;
  end;

  pMagickWandGenesis;
  Result := True;
  IMLog('MagickWand loaded from ' + FMagickPath);
end;

procedure TImageMagickManager.UnloadMagickDLL;
var
  I: Integer;
begin
  if FDllHandle <> NilHandle then
  begin
    if Assigned(pMagickWandTerminus) then
      pMagickWandTerminus;
    FreeLibrary(FDllHandle);
    FDllHandle := NilHandle;
    pMagickWandGenesis := nil;
    pMagickWandTerminus := nil;
    pNewMagickWand := nil;
    pDestroyMagickWand := nil;
    pMagickReadImageBlob := nil;
    pMagickGetImageBlob := nil;
    pMagickGetImagesBlob := nil;
    pMagickSetFormat := nil;
    pMagickSetImageFormat := nil;
    pMagickGetException := nil;
    pMagickCoalesceImages := nil;
    pMagickRelinquishMemory := nil;
    pMagickSetImageCompressionQuality := nil;
    pMagickSetIteratorIndex := nil;
    pMagickGetImageWidth := nil;
    pMagickGetImageHeight := nil;
    pMagickGetNumberImages := nil;
    pMagickGetImageFormat := nil;
  end;
  for I := High(FDependencyHandles) downto 0 do
    if FDependencyHandles[I] <> NilHandle then
      FreeLibrary(FDependencyHandles[I]);
  SetLength(FDependencyHandles, 0);
end;

function TImageMagickManager.GetException(wand: PMagickWand): String;
var
  Severity: Integer;
  Msg: PAnsiChar;
begin
  Result := '';
  if (wand = nil) or not Assigned(pMagickGetException) then
    Exit;
  Msg := pMagickGetException(wand, @Severity);
  if Msg <> nil then
  begin
    Result := String(AnsiString(Msg));
    if Assigned(pMagickRelinquishMemory) then
      pMagickRelinquishMemory(Msg);
  end;
end;

function TImageMagickManager.IsFormatSupported(const Format: String): Boolean;
begin
  Result := FSupportedFormats.IndexOf(LowerCase(Format)) <> -1;
end;

function IsAnimationFormat(const AFormat: String): Boolean;
var
  F: String;
begin
  F := LowerCase(AFormat);
  Result := (F = 'gif') or (F = 'webp') or (F = 'avif') or (F = 'jxl');
end;

function TImageMagickManager.WandConvertBlob(Stream: TMemoryStream;
  const OutputFormat, InputFormat: String; Coalesce: Boolean; LocalQuality: Integer): TMemoryStream;
var
  Wand, CoalescedWand: PMagickWand;
  BlobData: PByte;
  BlobLength: Size_t;
  FormatUpper: AnsiString;
  FrameCount: Size_t;
  WriteSingleFrame: Boolean;
  {$ifdef CPUX86}
  SavedCW: Word;
  {$endif}
begin
  {$ifdef CPUX86}
  SavedCW := Get8087CW;
  Set8087CW($133F);
  {$endif}
  Result := nil;
  BlobData := nil;
  try
    if not Assigned(pNewMagickWand) then
    begin
      SetLastError('MagickWand DLL not loaded');
      Exit;
    end;

    Wand := pNewMagickWand();
    if Wand = nil then
    begin
      SetLastError('Failed to create MagickWand');
      Exit;
    end;

    try
      Stream.Position := 0;
      if pMagickReadImageBlob(Wand, Stream.Memory, Stream.Size) <> MagickTrue then
      begin
        SetLastError('MagickReadImageBlob failed: ' + GetException(Wand));
        Exit;
      end;

      FrameCount := 1;
      if Assigned(pMagickGetNumberImages) then
        FrameCount := pMagickGetNumberImages(Wand);
      WriteSingleFrame := False;

      if FrameCount > 1 then
      begin
        if Coalesce or not IsAnimationFormat(OutputFormat) then
        begin
          if Assigned(pMagickCoalesceImages) then
          begin
            CoalescedWand := pMagickCoalesceImages(Wand);
            if CoalescedWand = nil then
            begin
              SetLastError('MagickCoalesceImages failed: ' + GetException(Wand));
              Exit;
            end;
            pDestroyMagickWand(Wand);
            Wand := CoalescedWand;
          end;
          WriteSingleFrame := True;
        end;
      end;

      if WriteSingleFrame and Assigned(pMagickSetIteratorIndex) then
        pMagickSetIteratorIndex(Wand, 0);

      if Assigned(pMagickSetImageCompressionQuality) then
        pMagickSetImageCompressionQuality(Wand, LocalQuality);

      FormatUpper := AnsiString(UpperCase(OutputFormat));
      if Assigned(pMagickSetFormat) then
        pMagickSetFormat(Wand, PAnsiChar(FormatUpper));
      if Assigned(pMagickSetImageFormat) and (pMagickSetImageFormat(Wand, PAnsiChar(FormatUpper)) <> MagickTrue) then
      begin
        SetLastError('MagickSetImageFormat failed: ' + GetException(Wand));
        Exit;
      end;

      if WriteSingleFrame and Assigned(pMagickGetImageBlob) then
      begin
        BlobData := pMagickGetImageBlob(Wand, @BlobLength)
      end
      else if Assigned(pMagickGetImagesBlob) then
        BlobData := pMagickGetImagesBlob(Wand, @BlobLength)
      else if Assigned(pMagickGetImageBlob) then
        BlobData := pMagickGetImageBlob(Wand, @BlobLength);

      if (BlobData <> nil) and (BlobLength > 0) then
      begin
        Result := TMemoryStream.Create;
        try
          Result.WriteBuffer(BlobData^, BlobLength);
          Result.Position := 0;
        except
          FreeAndNil(Result);
        end;
      end
      else
        SetLastError('MagickGetImage(s)Blob returned no data: ' + GetException(Wand));

      if (BlobData <> nil) and Assigned(pMagickRelinquishMemory) then
        pMagickRelinquishMemory(BlobData);
    finally
      pDestroyMagickWand(Wand);
    end;
  finally
    {$ifdef CPUX86}
    Set8087CW(SavedCW);
    {$endif}
  end;
end;

function TImageMagickManager.ConvertStream(Stream: TStream; const OutputFormat: String;
  Coalesce: Boolean; const InputFormat: String): TMemoryStream;
var
  InputMem: TMemoryStream;
  OwnInputMem: Boolean;
  LocalQuality: Integer;
begin
  Result := nil;
  if not FPathFound then
    Exit;
  if (Stream = nil) or (Stream.Size = 0) then
    Exit;

  FLock.Acquire;
  try
    LocalQuality := FQuality;
    FLastError := '';
  finally
    FLock.Release;
  end;

  OwnInputMem := not (Stream is TMemoryStream);
  if OwnInputMem then
  begin
    InputMem := TMemoryStream.Create;
    Stream.Position := 0;
    InputMem.CopyFrom(Stream, Stream.Size);
    InputMem.Position := 0;
  end
  else
    InputMem := TMemoryStream(Stream);

  try
    WaitForSingleObject(FSemaphore, INFINITE);
    try
      try
        Result := WandConvertBlob(InputMem, OutputFormat, InputFormat, Coalesce, LocalQuality);
      except
        on E: Exception do
          SetLastError('WandConvertBlob exception: ' + E.Message);
      end;
    finally
      ReleaseSemaphore(FSemaphore, 1, nil);
    end;
  finally
    if OwnInputMem then
      InputMem.Free;
  end;
end;

function TImageMagickManager.ConvertFiles(const FileList: TStrings): Boolean;
var
  i: Integer;
  InputStream: TFileStream;
  OutputStream: TMemoryStream;
  OutputFile, Ext: String;
  OkCount: Integer;
begin
  Result := False;
  if not FPathFound then
    Exit;
  if (FileList = nil) or (FileList.Count = 0) then
    Exit(True);

  OkCount := 0;
  for i := 0 to FileList.Count - 1 do
  begin
    if not FileExists(FileList[i]) then
      Continue;

    Ext := LowerCase(ExtractFileExt(FileList[i]));
    if Ext <> '' then
      Delete(Ext, 1, 1);
    OutputFile := ChangeFileExt(FileList[i], '.' + FSaveAs);

    InputStream := TFileStream.Create(FileList[i], fmOpenRead or fmShareDenyWrite);
    try
      OutputStream := ConvertStream(InputStream, FSaveAs, False, Ext);
      if OutputStream = nil then
        Continue;
      try
        OutputStream.SaveToFile(OutputFile);
        Inc(OkCount);
      finally
        OutputStream.Free;
      end;
    finally
      InputStream.Free;
    end;
  end;

  Result := OkCount = FileList.Count;
  if not Result then
    SetLastError(Format('converted %d of %d files', [OkCount, FileList.Count]));
end;

function TImageMagickManager.Identify(Stream: TStream; const InputFormat: String): String;
var
  Wand: PMagickWand;
  InputMem: TMemoryStream;
  OwnMem: Boolean;
  Width, Height, NumImages: Size_t;
  FormatStr: PAnsiChar;
  {$ifdef CPUX86}
  SavedCW: Word;
  {$endif}
begin
  Result := '';
  if not FPathFound then
    Exit;
  if (Stream = nil) or (Stream.Size = 0) then
    Exit;
  if not Assigned(pNewMagickWand) then
    Exit;

  OwnMem := not (Stream is TMemoryStream);
  if OwnMem then
  begin
    InputMem := TMemoryStream.Create;
    Stream.Position := 0;
    InputMem.CopyFrom(Stream, Stream.Size);
  end
  else
    InputMem := TMemoryStream(Stream);
  InputMem.Position := 0;

  {$ifdef CPUX86}
  SavedCW := Get8087CW;
  Set8087CW($133F);
  {$endif}
  try
    Wand := pNewMagickWand();
    if Wand = nil then
      Exit;
    try
      if pMagickReadImageBlob(Wand, InputMem.Memory, InputMem.Size) <> MagickTrue then
        Exit;

      Width := 0;
      Height := 0;
      NumImages := 0;
      FormatStr := nil;
      if Assigned(pMagickGetImageWidth) then
        Width := pMagickGetImageWidth(Wand);
      if Assigned(pMagickGetImageHeight) then
        Height := pMagickGetImageHeight(Wand);
      if Assigned(pMagickGetNumberImages) then
        NumImages := pMagickGetNumberImages(Wand);
      if Assigned(pMagickGetImageFormat) then
        FormatStr := pMagickGetImageFormat(Wand);

      Result := Format('Format: %s, Width: %d, Height: %d, Frames: %d',
        [String(AnsiString(FormatStr)), Width, Height, NumImages]);

      if (FormatStr <> nil) and Assigned(pMagickRelinquishMemory) then
        pMagickRelinquishMemory(FormatStr);
    finally
      pDestroyMagickWand(Wand);
    end;
  finally
    {$ifdef CPUX86}
    Set8087CW(SavedCW);
    {$endif}
    if OwnMem then
      InputMem.Free;
  end;
end;

initialization
  TImageMagickManager.FInitialized := False;

finalization
  TImageMagickManager.Finalize;

end.