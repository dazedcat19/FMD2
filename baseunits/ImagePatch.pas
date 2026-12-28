unit ImagePatch;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

type
  TImagePatchItem = record
    Left, Top, Width, Height: Double;
    Data: String;
  end;

  { TImagePatch }

  TImagePatch = class
  private
    FItems: array of TImagePatchItem;
    FJpegQuality: Integer;
    function GetCount: Integer;
  public
    constructor Create;
    procedure Clear;
    procedure Add(ALeft, ATop, AWidth, AHeight: Double; const ABase64Data: String);
    function Apply(input, output: TStream): Boolean;
    property Count: Integer read GetCount;
    property JpegQuality: Integer read FJpegQuality write FJpegQuality;
  end;

implementation

uses
  base64, FPImage, FPReadJPEG, FPReadPNG, FPWriteJPEG, FPWritePNG,
  ImgInfos, MemBitmap, webp, ImageMagickManager, MultiLog;

constructor TImagePatch.Create;
begin
  inherited Create;
  FJpegQuality := 80;
  SetLength(FItems, 0);
end;

function TImagePatch.GetCount: Integer;
begin
  Result := Length(FItems);
end;

procedure TImagePatch.Clear;
begin
  SetLength(FItems, 0);
end;

procedure TImagePatch.Add(ALeft, ATop, AWidth, AHeight: Double; const ABase64Data: String);
var
  n: Integer;
begin
  n := Length(FItems);
  SetLength(FItems, n + 1);
  FItems[n].Left := ALeft;
  FItems[n].Top := ATop;
  FItems[n].Width := AWidth;
  FItems[n].Height := AHeight;
  FItems[n].Data := DecodeStringBase64(ABase64Data);
end;

function ConvertedBlobMatchesFormat(AStream: TStream; const AExt: String): Boolean;
var
  Hdr: array[0..11] of Byte;
  N: Integer;
  E: String;
begin
  Result := False;
  E := LowerCase(AExt);
  if (AStream = nil) or (AStream.Size < 2) then
    Exit;
  AStream.Position := 0;
  N := AStream.Read(Hdr, SizeOf(Hdr));
  if N < 2 then
    Exit;
  if E = 'webp' then
    Result := (N >= 12) and (Hdr[0] = Ord('R')) and (Hdr[1] = Ord('I')) and
      (Hdr[2] = Ord('F')) and (Hdr[3] = Ord('F')) and (Hdr[8] = Ord('W')) and
      (Hdr[9] = Ord('E')) and (Hdr[10] = Ord('B')) and (Hdr[11] = Ord('P'))
  else if E = 'png' then
    Result := (Hdr[0] = $89) and (Hdr[1] = Ord('P')) and (Hdr[2] = Ord('N')) and (Hdr[3] = Ord('G'))
  else if E = 'jpg' then
    Result := (Hdr[0] = $FF) and (Hdr[1] = $D8)
  else if E = 'gif' then
    Result := (Hdr[0] = Ord('G')) and (Hdr[1] = Ord('I')) and (Hdr[2] = Ord('F'))
  else if E = 'bmp' then
    Result := (Hdr[0] = Ord('B')) and (Hdr[1] = Ord('M'))
  else if E = 'avif' then
    Result := (N >= 12) and (Hdr[4] = Ord('f')) and (Hdr[5] = Ord('t')) and
      (Hdr[6] = Ord('y')) and (Hdr[7] = Ord('p')) and (Hdr[8] = Ord('a')) and
      (Hdr[9] = Ord('v')) and (Hdr[10] = Ord('i')) and
      ((Hdr[11] = Ord('f')) or (Hdr[11] = Ord('s')))
  else if E = 'jxl' then
    Result := ((Hdr[0] = $FF) and (Hdr[1] = $0A)) or
      ((N >= 8) and (Hdr[4] = Ord('J')) and (Hdr[5] = Ord('X')) and
       (Hdr[6] = Ord('L')) and (Hdr[7] = Ord(' ')))
  else
    Result := True;
end;

function DecodeToMem(const AData: String; out AInputExt: String): TMemBitmap;
var
  ms: TMemoryStream;
  reader: TFPCustomImageReader;
  ext: String;
  converted: TMemoryStream;
begin
  Result := nil;
  AInputExt := '';
  if Length(AData) < 4 then Exit;
  ms := TMemoryStream.Create;
  try
    ms.WriteBuffer(AData[1], Length(AData));
    ms.Position := 0;

    try
      Result := WebPToMemBitmap(ms);
    except
      Result := nil;
    end;
    if Result <> nil then
    begin
      AInputExt := 'webp';
      Exit;
    end;

    ms.Position := 0;
    ext := LowerCase(GetImageStreamExt(ms));
    reader := nil;

    if ext = 'jpg' then
    begin
      AInputExt := 'jpg';
      reader := TFPReaderJPEG.Create;
    end
    else
    if ext = 'png' then
    begin
      AInputExt := 'png';
      reader := TFPReaderPNG.Create;
    end
    else
    if ((ext = 'avif') or (ext = 'jxl') or (ext = 'gif') or (ext = 'bmp')) and
      TImageMagickManager.Instance.PathFound then
    begin
      AInputExt := ext;
      converted := TImageMagickManager.Instance.ConvertStream(ms, 'png', True, ext);
      if converted = nil then
      begin
        Logger.SendError('ImagePatch: ImageMagick decode failed (' +
          TImageMagickManager.Instance.LastError + ')');
        Exit;
      end;
      try
        reader := TFPReaderPNG.Create;
        try
          Result := TMemBitmap.Create(0, 0);
          try
            converted.Position := 0;
            Result.LoadFromStream(converted, reader);
          except
            FreeAndNil(Result);
            raise;
          end;
        finally
          reader.Free;
        end;
      finally
        converted.Free;
      end;
      Exit;
    end
    else
      Exit;

    ms.Position := 0;
    try
      Result := TMemBitmap.Create(0, 0);
      try
        Result.LoadFromStream(ms, reader);
      except
        FreeAndNil(Result);
        raise;
      end;
    finally
      reader.Free;
    end;
  finally
    ms.Free;
  end;
end;

function TImagePatch.Apply(input, output: TStream): Boolean;
var
  data: String;
  base, patch, scaled: TMemBitmap;
  inputExt, patchExt: String;
  isJpeg: Boolean;
  i, dx, dy, boxw, boxh: Integer;
  jw: TFPWriterJPEG;
  pw: TFPWriterPNG;
  pngIntermediate: TMemoryStream;
  converted: TMemoryStream;
  written: Boolean;
begin
  Result := False;
  if (input = nil) or (output = nil) then Exit;

  input.Position := 0;
  SetLength(data, input.Size - input.Position);
  if Length(data) = 0 then Exit;
  input.ReadBuffer(data[1], Length(data));

  base := nil;
  try
    base := DecodeToMem(data, inputExt);
    if (base = nil) or (base.Width <= 0) or (base.Height <= 0) then
    begin
      Logger.SendError(Self.ClassName + '.Apply: could not decode source image');
      Exit;
    end;
    isJpeg := inputExt = 'jpg';

    for i := 0 to High(FItems) do
    begin
      patch := DecodeToMem(FItems[i].Data, patchExt);
      if patch = nil then
      begin
        Logger.SendError(Self.ClassName + '.Apply: could not decode patch #' + IntToStr(i));
        Continue;
      end;
      scaled := nil;
      try
        dx := Round(base.Width * FItems[i].Left / 100);
        dy := Round(base.Height * FItems[i].Top / 100);
        boxw := Round(base.Width * FItems[i].Width / 100);
        boxh := Round(base.Height * FItems[i].Height / 100);
        if (boxw > 0) and (boxh > 0) and ((boxw <> patch.Width) or (boxh <> patch.Height)) then
        begin
          scaled := patch.Resample(boxw, boxh);
          base.PutImage(dx, dy, scaled, dmSet);
        end
        else
          base.PutImage(dx, dy, patch, dmSet);
      finally
        scaled.Free;
        patch.Free;
      end;
    end;

    output.Position := 0;
    output.Size := 0;

    written := False;
    if inputExt = '' then
    begin
      Logger.SendError(Self.ClassName + '.Apply: input format not recognized, saving as PNG');
    end
    else if (inputExt = 'png') or (inputExt = 'jpg') then
    begin
      // native writer path (fallback below)
    end
    else if not TImageMagickManager.Instance.PathFound then
    begin
      Logger.SendError(Self.ClassName + '.Apply: ' + inputExt +
        ' input cannot be re-encoded without the bundled ImageMagick, saving as PNG');
    end
    else if not TImageMagickManager.Instance.IsFormatSupported(inputExt) then
    begin
      Logger.SendError(Self.ClassName + '.Apply: ' + inputExt +
        ' is not a writable format, saving as PNG');
    end
    else
    begin
      pngIntermediate := TMemoryStream.Create;
      converted := nil;
      try
        pw := TFPWriterPNG.Create;
        try
          pw.Indexed := False;
          pw.UseAlpha := base.HasTransparentPixels;
          base.SaveToStream(pngIntermediate, pw);
        finally
          pw.Free;
        end;
        pngIntermediate.Position := 0;
        if pngIntermediate.Size = 0 then
        begin
          Logger.SendError(Self.ClassName + '.Apply: PNG intermediate is empty, saving as PNG');
        end
        else
        begin
          converted := TImageMagickManager.Instance.ConvertStream(pngIntermediate, inputExt, False, 'png');
          if (converted <> nil) and ConvertedBlobMatchesFormat(converted, inputExt) then
          begin
            output.Position := 0;
            output.Size := 0;
            converted.Position := 0;
            output.CopyFrom(converted, converted.Size);
            output.Position := 0;
            written := True;
          end
          else
          begin
            if converted <> nil then
              Logger.SendError(Self.ClassName + '.Apply: ImageMagick re-encode to ' +
                inputExt + ' returned unexpected data (not ' + inputExt + ' bytes), saving as PNG')
            else
              Logger.SendError(Self.ClassName + '.Apply: ImageMagick re-encode to ' +
                inputExt + ' failed (' + TImageMagickManager.Instance.LastError +
                '), saving as PNG');
          end;
        end;
      finally
        converted.Free;
        pngIntermediate.Free;
      end;
    end;

    if not written then
    begin
      if isJpeg then
      begin
        jw := TFPWriterJPEG.Create;
        try
          jw.CompressionQuality := FJpegQuality;
          base.SaveToStream(output, jw);
        finally
          jw.Free;
        end;
      end
      else
      begin
        pw := TFPWriterPNG.Create;
        try
          pw.Indexed := False;
          pw.UseAlpha := base.HasTransparentPixels;
          base.SaveToStream(output, pw);
        finally
          pw.Free;
        end;
      end;
    end;
    output.Position := 0;
    Result := True;
  finally
    base.Free;
  end;
end;

end.
