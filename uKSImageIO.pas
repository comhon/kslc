unit uKSImageIO;

{
  uKSImageIO - the only place where TKSPixMap meets a graphics library.

  What it does:
    KSLoadPNGFile    PNG file  -> TKSPixMap   (once per asset, at load time)
    KSPixMapToBitmap TKSPixMap -> TBitmap     (once per screen update, one memory copy)

  Everything else in KSLC (rendering, compositing, merging) works on TKSPixMap only.

  Back-ends, chosen by compiler switches (see ksdefs.inc):
    FPC / Lazarus   fcl-image TFPReaderPNG (no LCL needed for loading) + LCL TBitmap.   TESTED
    Delphi VCL      pngimage (Delphi 7: Gustavo Daud's TPNGObject unit, which the original
                    KSLC used; Delphi 2009+: the built-in TPngImage) + TBitmap.ScanLine.
                    WRITTEN, NOT COMPILED here (no Delphi available) - please compile it.
    Delphi FMX      FMX.Graphics TBitmap.Map / ScanlineToAlphaColor.
                    WRITTEN, NOT COMPILED here - Android build still has to be tried.
}

{$I ksdefs.inc}

interface

uses
  Classes, SysUtils,
{$IFDEF KS_FPC}
  Graphics, GraphType, FPImage, FPReadPNG,
{$ELSE}
  {$IFDEF KS_FMX}
  FMX.Graphics, System.UITypes,
  {$ELSE}
    {$IFDEF KS_UNITSCOPES}
  Vcl.Graphics, Vcl.Imaging.pngimage,
    {$ELSE}
  Graphics, pngimage,
    {$ENDIF}
  {$ENDIF}
{$ENDIF}
  uKSPixMap;

type
  EKSImageError = class(Exception);

{ PNG colour type from the IHDR chunk: 0 grey, 2 RGB, 3 palette, 4 grey+alpha, 6 RGBA;
  -1 when the file cannot be read or is not a PNG. Used instead of library specific
  header access, so the "has a real alpha channel" decision is the same on every back-end
  (and the same as the original KSLC: only types 4 and 6 count). }
function KSPNGColorType(const FileName: string): Integer;

{ Loads a PNG as $AARRGGBB, non-premultiplied. Raises an exception when it cannot.
  HasAlphaChannel is True for colour types 4 and 6 only. }
procedure KSLoadPNGFile(const FileName: string; Dest: TKSPixMap; out HasAlphaChannel: Boolean);

{ Copies the pixmap into Bmp (resizing it). The alpha byte is ignored - compose onto an
  opaque background before calling this. }
procedure KSPixMapToBitmap(Src: TKSPixMap; Bmp: TBitmap);

{ TBitmap.SetSize exists in Free Pascal and in Delphi 2009+, not in Delphi 7. }
procedure KSBitmapSetSize(Bmp: TBitmap; AWidth, AHeight: Integer);

implementation

function KSPNGColorType(const FileName: string): Integer;
var
  f: TFileStream;
  h: array[0..25] of Byte;
begin
  Result := -1;
  try
    f := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  except
    Exit;
  end;
  try
    if f.Read(h, SizeOf(h)) = SizeOf(h) then
    begin
      if (h[0] = $89) and (h[1] = $50) and (h[2] = $4E) and (h[3] = $47) and
         (h[12] = Ord('I')) and (h[13] = Ord('H')) and (h[14] = Ord('D')) and (h[15] = Ord('R')) then
        Result := h[25];
    end;
  finally
    f.Free;
  end;
end;

{ ---------------------------------------------------------------------------- }
{$IFDEF KS_FPC}

procedure KSLoadPNGFile(const FileName: string; Dest: TKSPixMap; out HasAlphaChannel: Boolean);
var
  ct, x, y: Integer;
  img: TFPMemoryImage;
  rd: TFPReaderPNG;
  c: TFPColor;
  row: PKSPixelArray;
begin
  ct := KSPNGColorType(FileName);
  HasAlphaChannel := (ct = 4) or (ct = 6);
  img := TFPMemoryImage.Create(0, 0);
  try
    rd := TFPReaderPNG.Create;
    try
      img.LoadFromFile(FileName, rd);
    finally
      rd.Free;
    end;
    Dest.SetSize(img.Width, img.Height);
    for y := 0 to img.Height - 1 do
    begin
      row := Dest.ScanLine[y];
      for x := 0 to img.Width - 1 do
      begin
        c := img.Colors[x, y];
        // fcl-image keeps 16 bits per channel; 8-bit input is stored as v*257, so shr 8 is exact
        row^[x] := KSMakePixel(Byte(c.alpha shr 8), Byte(c.red shr 8),
                               Byte(c.green shr 8), Byte(c.blue shr 8));
      end;
    end;
  finally
    img.Free;
  end;
end;

procedure KSPixMapToBitmap(Src: TKSPixMap; Bmp: TBitmap);
var
  raw: TRawImage;
begin
  if Src.Empty then
  begin
    Bmp.SetSize(0, 0);
    Exit;
  end;
  // $AARRGGBB little endian = bytes B,G,R,A in memory = this description (alpha unused)
  raw.Init;
  raw.Description.Init_BPP32_B8G8R8_BIO_TTB(Src.Width, Src.Height);
  raw.Data := PByte(Src.Data);
  raw.DataSize := Src.Width * Src.Height * SizeOf(TKSPixel);
  Bmp.LoadFromRawImage(raw, False);     // False: the bitmap makes its own copy
end;

{$ELSE}
{$IFDEF KS_FMX}

procedure KSLoadPNGFile(const FileName: string; Dest: TKSPixMap; out HasAlphaChannel: Boolean);
var
  ct, y: Integer;
  bmp: TBitmap;
  data: TBitmapData;
begin
  ct := KSPNGColorType(FileName);
  HasAlphaChannel := (ct = 4) or (ct = 6);
  bmp := TBitmap.Create;
  try
    bmp.LoadFromFile(FileName);
    Dest.SetSize(bmp.Width, bmp.Height);
    if bmp.Map(TMapAccess.Read, data) then
    try
      for y := 0 to bmp.Height - 1 do
        // TAlphaColor is $AARRGGBB, exactly TKSPixel
        ScanlineToAlphaColor(data.GetScanline(y), PAlphaColor(Dest.ScanLine[y]),
          bmp.Width, data.PixelFormat);
    finally
      bmp.Unmap(data);
    end
    else
      raise EKSImageError.Create('Cannot read bitmap data of "' + FileName + '"');
  finally
    bmp.Free;
  end;
end;

procedure KSPixMapToBitmap(Src: TKSPixMap; Bmp: TBitmap);
var
  y: Integer;
  data: TBitmapData;
begin
  Bmp.SetSize(Src.Width, Src.Height);
  if Src.Empty then Exit;
  if Bmp.Map(TMapAccess.Write, data) then
  try
    for y := 0 to Src.Height - 1 do
      AlphaColorToScanline(PAlphaColor(Src.ScanLine[y]), data.GetScanline(y),
        Src.Width, data.PixelFormat);
  finally
    Bmp.Unmap(data);
  end;
end;

{$ELSE}

{ Delphi VCL }

type
  TKSByteArr = array[0..MaxInt div 2] of Byte;
  PKSByteArr = ^TKSByteArr;

procedure KSLoadPNGFile(const FileName: string; Dest: TKSPixMap; out HasAlphaChannel: Boolean);
var
  ct, x, y: Integer;
  png: {$IFDEF KS_UNICODE}TPngImage{$ELSE}TPNGObject{$ENDIF};
  row: PKSPixelArray;
  alp: PKSByteArr;
  col: Integer;
  a: Byte;
begin
  ct := KSPNGColorType(FileName);
  HasAlphaChannel := (ct = 4) or (ct = 6);
  png := {$IFDEF KS_UNICODE}TPngImage{$ELSE}TPNGObject{$ENDIF}.Create;
  try
    png.LoadFromFile(FileName);
    Dest.SetSize(png.Width, png.Height);
    for y := 0 to png.Height - 1 do
    begin
      row := Dest.ScanLine[y];
      if HasAlphaChannel then
        alp := PKSByteArr(png.AlphaScanline[y])
      else
        alp := nil;
      for x := 0 to png.Width - 1 do
      begin
        col := Integer(png.Pixels[x, y]);           // TColor: $00BBGGRR
        if alp <> nil then a := alp^[x] else a := 255;
        row^[x] := KSMakePixel(a, Byte(col), Byte(col shr 8), Byte(col shr 16));
      end;
    end;
  finally
    png.Free;
  end;
end;

procedure KSPixMapToBitmap(Src: TKSPixMap; Bmp: TBitmap);
var
  y: Integer;
begin
  Bmp.PixelFormat := pf32bit;
  Bmp.Width := Src.Width;
  Bmp.Height := Src.Height;
  for y := 0 to Src.Height - 1 do
    Move(Src.ScanLine[y]^, Bmp.ScanLine[y]^, Src.Width * SizeOf(TKSPixel));
end;

{$ENDIF}
{$ENDIF}

procedure KSBitmapSetSize(Bmp: TBitmap; AWidth, AHeight: Integer);
begin
{$IFDEF KS_VCL}
  if (Bmp.Width <> AWidth) then Bmp.Width := AWidth;
  if (Bmp.Height <> AHeight) then Bmp.Height := AHeight;
{$ELSE}
  Bmp.SetSize(AWidth, AHeight);
{$ENDIF}
end;

end.
