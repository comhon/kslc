unit uKSPixMap;

{
  uKSPixMap - compiler- and platform-neutral 32-bit pixel buffer for KSLC.

  This is the same idea the original Delphi KSLC used ("array of integer" per layer,
  composited with an alpha mix), but wrapped in a small class with clipped blits, so
  the rendering code does not depend on VCL, LCL, FMX, pngimage or IntfGraphics at all.

  Pixel format: $AARRGGBB, NOT premultiplied. On little-endian machines the bytes in
  memory are B,G,R,A - which is exactly a Windows 32-bit DIB, FMX TPixelFormat.BGRA and
  a Lazarus TLazIntfImage with a B8G8R8A8 description. So handing a TKSPixMap to the
  screen is one straight Move() of Width*Height*4 bytes, no per-pixel conversion.

  Compiles with Delphi 7, Delphi 11 (also 64-bit / Android) and Free Pascal.
  Loading PNGs and putting pixels on screen is NOT done here (see uKSImageIO).
}

{$I ksdefs.inc}

interface

type
  TKSPixel = LongWord;
  PKSPixel = ^TKSPixel;
  TKSPixelArray = array[0..(MaxInt div SizeOf(TKSPixel)) - 1] of TKSPixel;
  PKSPixelArray = ^TKSPixelArray;

const
  KS_PIX_TRANSPARENT = TKSPixel($00000000);
  KS_PIX_MAGENTA     = TKSPixel($00FF00FF);   // colour key used by old tilesets (RGB part only)

{ Pixel helpers }
function KSMakePixel(A, R, G, B: Byte): TKSPixel;
{ Source-over blend of Src on Dst, both non-premultiplied $AARRGGBB. }
function KSBlendPixel(Dst, Src: TKSPixel): TKSPixel;

type
  TKSPixMap = class
  private
    FWidth: Integer;
    FHeight: Integer;
    FData: array of TKSPixel;     // Width*Height pixels + a few guard pixels
    function  GetScanLine(Y: Integer): PKSPixelArray;
    function  GetPixel(X, Y: Integer): TKSPixel;
    procedure SetPixel(X, Y: Integer; Value: TKSPixel);
    function  GetData: PKSPixelArray;
    function  GetEmpty: Boolean;
  public
    constructor Create(AWidth: Integer = 0; AHeight: Integer = 0);

    { Reallocates; the new content is fully transparent. }
    procedure SetSize(AWidth, AHeight: Integer);
    procedure Assign(Source: TKSPixMap);
    { Everything -> $00000000. }
    procedure Clear;
    procedure Fill(Color: TKSPixel);
    procedure FillRect(X, Y, W, H: Integer; Color: TKSPixel);

    { Overwrites destination pixels (alpha included) with the source rectangle.
      Both rectangles are clipped, any rectangle may stick out of either map.
      Src must not be Self. }
    procedure CopyFrom(Src: TKSPixMap; SrcX, SrcY, W, H, DstX, DstY: Integer);
    { Same, but alpha-blends (source over destination). }
    procedure BlendFrom(Src: TKSPixMap; SrcX, SrcY, W, H, DstX, DstY: Integer);
    { Fills the rectangle (DstX,DstY,W,H) by repeating Src, with Src's (0,0) placed at
      (OriginX,OriginY). Used for backgrounds / gradients. Overwrites. }
    procedure TileFrom(Src: TKSPixMap; DstX, DstY, W, H, OriginX, OriginY: Integer);

    { Pixels whose RGB equals Key (alpha ignored) become $00000000. }
    procedure ApplyColorKey(Key: TKSPixel);
    { Sets alpha to 255 on every pixel (for PNGs that have no alpha channel). }
    procedure MakeOpaque;

    { True when the guard pixels after the data were not overwritten (debug aid). }
    function  GuardIntact: Boolean;

    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property Empty: Boolean read GetEmpty;
    property Pixels[X, Y: Integer]: TKSPixel read GetPixel write SetPixel;
    { Pointer to the first pixel of row Y (nil when the map is empty). }
    property ScanLine[Y: Integer]: PKSPixelArray read GetScanLine;
    { Pointer to the whole buffer, Width*Height*4 bytes. }
    property Data: PKSPixelArray read GetData;
  end;

implementation

const
  GUARD_COUNT = 4;
  GUARD_VALUE = TKSPixel($A5C3E1B7);

{ ---------------------------------------------------------------------------- }
{ pixel helpers }

function Div255(X: LongWord): LongWord; {$IFDEF KS_INLINE}inline;{$ENDIF}
begin
  // exact rounded X/255 for 0 <= X <= 65025
  X := X + 128;
  Result := (X + (X shr 8)) shr 8;
end;

function KSMakePixel(A, R, G, B: Byte): TKSPixel;
begin
  Result := (TKSPixel(A) shl 24) or (TKSPixel(R) shl 16) or (TKSPixel(G) shl 8) or TKSPixel(B);
end;

function KSBlendPixel(Dst, Src: TKSPixel): TKSPixel;
var
  sa, da, ia, ws, wd, wt, oa: LongWord;
begin
  sa := Src shr 24;
  if sa = 0 then
  begin
    Result := Dst;
    Exit;
  end;
  if sa = 255 then
  begin
    Result := Src;
    Exit;
  end;
  da := Dst shr 24;
  if da = 0 then
  begin
    Result := Src;
    Exit;
  end;
  ia := 255 - sa;
  if da = 255 then
  begin
    // opaque destination (the usual case when composing the final room image)
    Result := $FF000000 or
      (Div255(((Src shr 16) and $FF) * sa + ((Dst shr 16) and $FF) * ia) shl 16) or
      (Div255(((Src shr 8) and $FF) * sa + ((Dst shr 8) and $FF) * ia) shl 8) or
       Div255((Src and $FF) * sa + (Dst and $FF) * ia);
    Exit;
  end;
  // both partly transparent: proper non-premultiplied "over".
  // Weights are kept at x255 precision (no early rounding) so that nearly transparent
  // results do not get a skewed colour.
  ws := sa * 255;                  // source weight
  wd := da * ia;                   // destination weight (da * (1 - sa))
  wt := ws + wd;                   // 1..65025
  oa := (wt + 127) div 255;        // result alpha
  Result := (oa shl 24) or
    ((((Src shr 16) and $FF) * ws + ((Dst shr 16) and $FF) * wd + (wt shr 1)) div wt shl 16) or
    ((((Src shr 8) and $FF) * ws + ((Dst shr 8) and $FF) * wd + (wt shr 1)) div wt shl 8) or
     (((Src and $FF) * ws + (Dst and $FF) * wd + (wt shr 1)) div wt);
end;

{ Clips a blit. Returns False when nothing is left to draw. }
function ClipBlit(SrcW, SrcH, DstW, DstH: Integer;
  var SX, SY, W, H, DX, DY: Integer): Boolean;
begin
  Result := False;
  if (W <= 0) or (H <= 0) then Exit;
  // clip against the source
  if SX < 0 then begin Inc(DX, -SX); Dec(W, -SX); SX := 0; end;
  if SY < 0 then begin Inc(DY, -SY); Dec(H, -SY); SY := 0; end;
  if SX + W > SrcW then W := SrcW - SX;
  if SY + H > SrcH then H := SrcH - SY;
  // clip against the destination
  if DX < 0 then begin Inc(SX, -DX); Dec(W, -DX); DX := 0; end;
  if DY < 0 then begin Inc(SY, -DY); Dec(H, -DY); DY := 0; end;
  if DX + W > DstW then W := DstW - DX;
  if DY + H > DstH then H := DstH - DY;
  Result := (W > 0) and (H > 0);
end;

{ ---------------------------------------------------------------------------- }
{ TKSPixMap }

constructor TKSPixMap.Create(AWidth: Integer; AHeight: Integer);
begin
  inherited Create;
  SetSize(AWidth, AHeight);
end;

procedure TKSPixMap.SetSize(AWidth, AHeight: Integer);
var
  i, n: Integer;
begin
  if AWidth < 0 then AWidth := 0;
  if AHeight < 0 then AHeight := 0;
  FWidth := AWidth;
  FHeight := AHeight;
  n := AWidth * AHeight;
  FData := nil;                       // drop old content so SetLength zero-fills
  if n = 0 then Exit;
  SetLength(FData, n + GUARD_COUNT);
  FillChar(FData[0], n * SizeOf(TKSPixel), 0);   // do not rely on SetLength zero-filling
  for i := 0 to GUARD_COUNT - 1 do
    FData[n + i] := GUARD_VALUE;
end;

procedure TKSPixMap.Assign(Source: TKSPixMap);
begin
  if Source = Self then Exit;
  SetSize(Source.FWidth, Source.FHeight);
  if FWidth * FHeight > 0 then
    Move(Source.FData[0], FData[0], FWidth * FHeight * SizeOf(TKSPixel));
end;

procedure TKSPixMap.Clear;
begin
  if FWidth * FHeight > 0 then
    FillChar(FData[0], FWidth * FHeight * SizeOf(TKSPixel), 0);
end;

procedure TKSPixMap.Fill(Color: TKSPixel);
begin
  FillRect(0, 0, FWidth, FHeight, Color);
end;

procedure TKSPixMap.FillRect(X, Y, W, H: Integer; Color: TKSPixel);
var
  i, j: Integer;
  row: PKSPixelArray;
begin
  if X < 0 then begin Dec(W, -X); X := 0; end;
  if Y < 0 then begin Dec(H, -Y); Y := 0; end;
  if X + W > FWidth then W := FWidth - X;
  if Y + H > FHeight then H := FHeight - Y;
  if (W <= 0) or (H <= 0) then Exit;
  if Color = 0 then
  begin
    for j := Y to Y + H - 1 do
      FillChar(GetScanLine(j)^[X], W * SizeOf(TKSPixel), 0);
    Exit;
  end;
  for j := Y to Y + H - 1 do
  begin
    row := GetScanLine(j);
    for i := X to X + W - 1 do
      row^[i] := Color;
  end;
end;

procedure TKSPixMap.CopyFrom(Src: TKSPixMap; SrcX, SrcY, W, H, DstX, DstY: Integer);
var
  j: Integer;
begin
  if (Src = nil) or (Src = Self) then Exit;
  if not ClipBlit(Src.FWidth, Src.FHeight, FWidth, FHeight, SrcX, SrcY, W, H, DstX, DstY) then Exit;
  for j := 0 to H - 1 do
    Move(Src.GetScanLine(SrcY + j)^[SrcX], GetScanLine(DstY + j)^[DstX], W * SizeOf(TKSPixel));
end;

procedure TKSPixMap.BlendFrom(Src: TKSPixMap; SrcX, SrcY, W, H, DstX, DstY: Integer);
var
  i, j: Integer;
  s, d: PKSPixelArray;
  sp: TKSPixel;
begin
  if (Src = nil) or (Src = Self) then Exit;
  if not ClipBlit(Src.FWidth, Src.FHeight, FWidth, FHeight, SrcX, SrcY, W, H, DstX, DstY) then Exit;
  for j := 0 to H - 1 do
  begin
    s := Src.GetScanLine(SrcY + j);
    d := GetScanLine(DstY + j);
    for i := 0 to W - 1 do
    begin
      sp := s^[SrcX + i];
      case sp shr 24 of
        0: ;                                  // fully transparent: nothing to do
        255: d^[DstX + i] := sp;              // fully opaque: plain copy
      else
        d^[DstX + i] := KSBlendPixel(d^[DstX + i], sp);
      end;
    end;
  end;
end;

procedure TKSPixMap.TileFrom(Src: TKSPixMap; DstX, DstY, W, H, OriginX, OriginY: Integer);
var
  i, j, sx, sy, sx0: Integer;
  s, d: PKSPixelArray;
begin
  if (Src = nil) or (Src = Self) or Src.Empty then Exit;
  // clip the destination rectangle
  if DstX < 0 then begin Dec(W, -DstX); DstX := 0; end;
  if DstY < 0 then begin Dec(H, -DstY); DstY := 0; end;
  if DstX + W > FWidth then W := FWidth - DstX;
  if DstY + H > FHeight then H := FHeight - DstY;
  if (W <= 0) or (H <= 0) then Exit;

  sx0 := (DstX - OriginX) mod Src.FWidth;
  if sx0 < 0 then Inc(sx0, Src.FWidth);
  for j := DstY to DstY + H - 1 do
  begin
    sy := (j - OriginY) mod Src.FHeight;
    if sy < 0 then Inc(sy, Src.FHeight);
    s := Src.GetScanLine(sy);
    d := GetScanLine(j);
    sx := sx0;
    for i := DstX to DstX + W - 1 do
    begin
      d^[i] := s^[sx];
      Inc(sx);
      if sx >= Src.FWidth then sx := 0;
    end;
  end;
end;

procedure TKSPixMap.ApplyColorKey(Key: TKSPixel);
var
  i, n: Integer;
begin
  Key := Key and $00FFFFFF;
  n := FWidth * FHeight;
  for i := 0 to n - 1 do
    if (FData[i] and $00FFFFFF) = Key then
      FData[i] := 0;
end;

procedure TKSPixMap.MakeOpaque;
var
  i, n: Integer;
begin
  n := FWidth * FHeight;
  for i := 0 to n - 1 do
    FData[i] := FData[i] or $FF000000;
end;

function TKSPixMap.GuardIntact: Boolean;
var
  i, n: Integer;
begin
  Result := True;
  n := FWidth * FHeight;
  if n = 0 then Exit;
  for i := 0 to GUARD_COUNT - 1 do
    if FData[n + i] <> GUARD_VALUE then
    begin
      Result := False;
      Exit;
    end;
end;

function TKSPixMap.GetScanLine(Y: Integer): PKSPixelArray;
begin
  if (Y < 0) or (Y >= FHeight) or (FWidth = 0) then
    Result := nil
  else
    Result := PKSPixelArray(@FData[Y * FWidth]);
end;

function TKSPixMap.GetData: PKSPixelArray;
begin
  if FWidth * FHeight = 0 then
    Result := nil
  else
    Result := PKSPixelArray(@FData[0]);
end;

function TKSPixMap.GetEmpty: Boolean;
begin
  Result := (FWidth = 0) or (FHeight = 0);
end;

function TKSPixMap.GetPixel(X, Y: Integer): TKSPixel;
begin
  if (X < 0) or (X >= FWidth) or (Y < 0) or (Y >= FHeight) then
    Result := 0
  else
    Result := FData[Y * FWidth + X];
end;

procedure TKSPixMap.SetPixel(X, Y: Integer; Value: TKSPixel);
begin
  if (X < 0) or (X >= FWidth) or (Y < 0) or (Y >= FHeight) then Exit;
  FData[Y * FWidth + X] := Value;
end;

end.
