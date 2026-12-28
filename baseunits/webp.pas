unit webp;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, MemBitmap, ImageMagickManager;

function IsWebPModuleLoaded: Boolean;
procedure InitWebPModule;
procedure DestroyWebPModule;
function WebPToMemBitmap(webp: TMemoryStream): TMemBitmap;
function WebPGetVersion: String;

implementation

function IsWebPModuleLoaded: Boolean;
begin
  Result := TImageMagickManager.Instance.PathFound;
end;

procedure InitWebPModule;
begin
  // nothing to do here anymore (kept for interface compatibility)
end;

procedure DestroyWebPModule;
begin
  // MagickWandTerminus is handled by TImageMagickManager.Finalize
end;

function WebPToMemBitmap(webp: TMemoryStream): TMemBitmap;
var
  imgMagick: TImageMagickManager;
  Output: TMemoryStream;
begin
  Result := nil;
  if (webp = nil) or (webp.Size = 0) then
    Exit;

  imgMagick := TImageMagickManager.Instance;
  if not imgMagick.PathFound then
    Exit;

  Output := imgMagick.ConvertStream(webp, 'bmp', True, 'webp');
  if Output = nil then
    Exit;
  try
    if Output.Size = 0 then
      Exit;
    Output.Position := 0;
    Result := TMemBitmap.Create(0, 0);
    try
      Result.LoadFromStream(Output);
    except
      FreeAndNil(Result);
    end;
  finally
    Output.Free;
  end;
end;

function WebPGetVersion: String;
begin
  Result := 'ImageMagick';
end;

end.
