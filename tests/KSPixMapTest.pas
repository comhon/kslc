program KSPixMapTest;

{
  Console test + micro benchmark for uKSPixMap.

  Free Pascal:
    fpc -Mdelphi -O2 -dKS_CHECKS -Fu.. -Fi.. KSPixMapTest.pas
  Delphi: add the parent directory to the search path and build as a console app.
}

{$I ../ksdefs.inc}
{$APPTYPE CONSOLE}

uses
  SysUtils, uKSPixMap;

var
  Failures: Integer = 0;
  Checks: Integer = 0;

procedure Check(Cond: Boolean; const Msg: string);
begin
  Inc(Checks);
  if not Cond then
  begin
    Inc(Failures);
    if Failures <= 20 then WriteLn('FAIL: ', Msg);
  end;
end;

function RandPixel: TKSPixel;
var
  a: Integer;
begin
  case Random(4) of
    0: a := 0;
    1: a := 255;
    else a := Random(256);
  end;
  Result := KSMakePixel(a, Random(256), Random(256), Random(256));
end;

procedure RandomFill(M: TKSPixMap);
var
  x, y: Integer;
begin
  for y := 0 to M.Height - 1 do
    for x := 0 to M.Width - 1 do
      M.Pixels[x, y] := RandPixel;
end;

function SameMaps(A, B: TKSPixMap): Boolean;
var
  x, y: Integer;
begin
  Result := (A.Width = B.Width) and (A.Height = B.Height);
  if not Result then Exit;
  for y := 0 to A.Height - 1 do
    for x := 0 to A.Width - 1 do
      if A.Pixels[x, y] <> B.Pixels[x, y] then
      begin
        Result := False;
        Exit;
      end;
end;

{ ---- 1. blend maths against a floating point reference ---- }

function ChannelDiff(A, B: TKSPixel; Shift: Integer): Integer;
begin
  Result := Abs(Integer((A shr Shift) and $FF) - Integer((B shr Shift) and $FF));
end;

procedure TestBlendMath;
var
  i, worst: Integer;
  d, s, r: TKSPixel;
  sa, da, oa, ch, ref: Double;
  sh, diff: Integer;
  refPix: TKSPixel;
  sc, dc: Double;
begin
  worst := 0;
  for i := 1 to 300000 do
  begin
    d := RandPixel;
    s := RandPixel;
    r := KSBlendPixel(d, s);
    sa := (s shr 24) / 255;
    da := (d shr 24) / 255;
    oa := sa + da * (1 - sa);
    refPix := 0;
    if oa > 0 then
    begin
      refPix := TKSPixel(Round(oa * 255)) shl 24;
      for sh := 0 to 2 do
      begin
        sc := (s shr (sh * 8)) and $FF;
        dc := (d shr (sh * 8)) and $FF;
        ch := (sc * sa + dc * da * (1 - sa)) / oa;
        refPix := refPix or (TKSPixel(Round(ch)) shl (sh * 8));
      end;
    end;
    diff := ChannelDiff(r, refPix, 24);
    if oa > 0 then
      for sh := 0 to 2 do
        if ChannelDiff(r, refPix, sh * 8) > diff then diff := ChannelDiff(r, refPix, sh * 8);
    // colour of a (nearly) transparent result is meaningless, only alpha matters then
    if (oa * 255 < 3) then diff := ChannelDiff(r, refPix, 24);
    if diff > worst then worst := diff;
  end;
  Check(worst <= 2, 'blend deviates from float reference by ' + IntToStr(worst));
  WriteLn('  blend: worst channel deviation from float reference = ', worst);

  // identities
  Check(KSBlendPixel($FF102030, $00FFFFFF) = $FF102030, 'transparent source keeps dst');
  Check(KSBlendPixel($FF102030, $FFAABBCC) = $FFAABBCC, 'opaque source replaces dst');
  Check(KSBlendPixel($00000000, $80102030) = $80102030, 'transparent dst takes src');
  Check(KSBlendPixel($FFFFFFFF, $80FFFFFF) = $FFFFFFFF, 'white over white stays white (original MixColor gave 254)');
  Check(KSBlendPixel($FF000000, $80FF0000) shr 24 = $FF, 'blend onto opaque stays opaque');
end;

{ ---- 2. clipping fuzz: CopyFrom / BlendFrom against a naive reference ---- }

procedure RefBlit(Dst, Src: TKSPixMap; SX, SY, W, H, DX, DY: Integer; DoBlend: Boolean);
var
  i, j: Integer;
begin
  for j := 0 to H - 1 do
    for i := 0 to W - 1 do
      if (SX + i >= 0) and (SX + i < Src.Width) and (SY + j >= 0) and (SY + j < Src.Height) and
         (DX + i >= 0) and (DX + i < Dst.Width) and (DY + j >= 0) and (DY + j < Dst.Height) then
      begin
        if DoBlend then
          Dst.Pixels[DX + i, DY + j] := KSBlendPixel(Dst.Pixels[DX + i, DY + j], Src.Pixels[SX + i, SY + j])
        else
          Dst.Pixels[DX + i, DY + j] := Src.Pixels[SX + i, SY + j];
      end;
end;

procedure TestBlitFuzz;
var
  n, bad: Integer;
  src, dst, ref: TKSPixMap;
  sx, sy, w, h, dx, dy: Integer;
  doBlend: Boolean;
begin
  bad := 0;
  for n := 1 to 6000 do
  begin
    src := TKSPixMap.Create(1 + Random(9), 1 + Random(9));
    dst := TKSPixMap.Create(1 + Random(9), 1 + Random(9));
    ref := TKSPixMap.Create;
    try
      RandomFill(src);
      RandomFill(dst);
      ref.Assign(dst);
      sx := Random(19) - 5;  sy := Random(19) - 5;
      w  := Random(17) - 2;  h  := Random(17) - 2;
      dx := Random(21) - 7;  dy := Random(21) - 7;
      doBlend := Random(2) = 0;
      RefBlit(ref, src, sx, sy, w, h, dx, dy, doBlend);
      if doBlend then dst.BlendFrom(src, sx, sy, w, h, dx, dy)
                 else dst.CopyFrom(src, sx, sy, w, h, dx, dy);
      if (not SameMaps(dst, ref)) or (not dst.GuardIntact) then
      begin
        Inc(bad);
        if bad <= 3 then
          WriteLn(Format('  mismatch: src %dx%d dst %dx%d rect s(%d,%d) %dx%d d(%d,%d) blend=%s',
            [src.Width, src.Height, dst.Width, dst.Height, sx, sy, w, h, dx, dy, BoolToStr(doBlend, True)]));
      end;
    finally
      ref.Free; dst.Free; src.Free;
    end;
  end;
  Check(bad = 0, 'clipping fuzz mismatches: ' + IntToStr(bad));
  WriteLn('  blit fuzz: 6000 random clipped blits, mismatches = ', bad);
end;

{ ---- 3. TileFrom, FillRect, ColorKey ---- }

function PMod(A, B: Integer): Integer;
begin
  Result := A mod B;
  if Result < 0 then Inc(Result, B);
end;

procedure TestTileFillKey;
var
  n, x, y, bad: Integer;
  src, dst, ref: TKSPixMap;
  dx, dy, w, h, ox, oy: Integer;
begin
  bad := 0;
  for n := 1 to 3000 do
  begin
    src := TKSPixMap.Create(1 + Random(5), 1 + Random(5));
    dst := TKSPixMap.Create(1 + Random(12), 1 + Random(12));
    ref := TKSPixMap.Create;
    try
      RandomFill(src);
      RandomFill(dst);
      ref.Assign(dst);
      dx := Random(17) - 4; dy := Random(17) - 4;
      w := Random(16) - 1;  h := Random(16) - 1;
      ox := Random(21) - 10; oy := Random(21) - 10;
      for y := 0 to h - 1 do
        for x := 0 to w - 1 do
          if (dx + x >= 0) and (dx + x < ref.Width) and (dy + y >= 0) and (dy + y < ref.Height) then
            ref.Pixels[dx + x, dy + y] := src.Pixels[PMod(dx + x - ox, src.Width), PMod(dy + y - oy, src.Height)];
      dst.TileFrom(src, dx, dy, w, h, ox, oy);
      if (not SameMaps(dst, ref)) or (not dst.GuardIntact) then Inc(bad);
    finally
      ref.Free; dst.Free; src.Free;
    end;
  end;
  Check(bad = 0, 'TileFrom mismatches: ' + IntToStr(bad));
  WriteLn('  tile fuzz: mismatches = ', bad);

  // FillRect clipping
  dst := TKSPixMap.Create(5, 4);
  try
    dst.FillRect(-3, -3, 5, 5, $FF112233);          // covers (0..1, 0..1)
    dst.FillRect(3, 2, 10, 10, $FF445566);          // covers (3..4, 2..3)
    Check(dst.Pixels[0, 0] = $FF112233, 'FillRect top-left');
    Check(dst.Pixels[1, 1] = $FF112233, 'FillRect top-left inner');
    Check(dst.Pixels[2, 2] = 0, 'FillRect gap untouched');
    Check(dst.Pixels[4, 3] = $FF445566, 'FillRect bottom-right');
    Check(dst.GuardIntact, 'FillRect guard');
  finally
    dst.Free;
  end;

  // colour key (old tilesets use magenta as "transparent")
  src := TKSPixMap.Create(3, 1);
  try
    src.Pixels[0, 0] := $FFFF00FF;
    src.Pixels[1, 0] := $FF123456;
    src.Pixels[2, 0] := $80FF00FF;
    src.ApplyColorKey(KS_PIX_MAGENTA);
    Check(src.Pixels[0, 0] = 0, 'colour key removes magenta');
    Check(src.Pixels[1, 0] = $FF123456, 'colour key keeps others');
    Check(src.Pixels[2, 0] = 0, 'colour key ignores alpha');
    src.Pixels[1, 0] := $00123456;
    src.MakeOpaque;
    Check(src.Pixels[1, 0] = $FF123456, 'MakeOpaque');
  finally
    src.Free;
  end;
end;

{ ---- 3b. a new pixmap must be transparent whatever the heap contained ----
  (the Lazarus port created its layers with uninitialised memory: issue #7) }

procedure TestZeroInit;
var
  junk: array[0..39] of Pointer;
  i, bad, n: Integer;
  m: TKSPixMap;
begin
  // dirty the heap with a recognisable pattern and give it back
  for i := 0 to High(junk) do
  begin
    GetMem(junk[i], 800000);
    FillChar(junk[i]^, 800000, $AB);
  end;
  for i := 0 to High(junk) do FreeMem(junk[i]);

  m := TKSPixMap.Create(650, 290);
  try
    bad := 0;
    for n := 0 to 650 * 290 - 1 do
      if m.Data^[n] <> 0 then Inc(bad);
    Check(bad = 0, 'new pixmap has non-transparent pixels: ' + IntToStr(bad));
    m.Fill($FFABABAB);
    m.SetSize(650, 290);          // resize in place: must be cleared again
    bad := 0;
    for n := 0 to 650 * 290 - 1 do
      if m.Data^[n] <> 0 then Inc(bad);
    Check(bad = 0, 'resized pixmap has non-transparent pixels: ' + IntToStr(bad));
    Check(m.GuardIntact, 'zero-init guard');
  finally
    m.Free;
  end;
end;

{ ---- 4. benchmark: what KSLC does for one room redraw ---- }

function NowMs: Double;
begin
  Result := Now * 86400000.0;
end;

procedure Benchmark;
const
  W = 650; H = 290; ITER = 200;
  Order: array[0..8] of Integer = (0, 1, 2, 4, 5, 3, 6, 7, 8);
var
  layers: array[0..8] of TKSPixMap;
  room, tileset: TKSPixMap;
  i, k, t0, tx, ty: Integer;
  start, dur: Double;
begin
  tileset := TKSPixMap.Create(384, 192);
  room := TKSPixMap.Create(W, H);
  try
    RandomFill(tileset);
    for i := 0 to 8 do
    begin
      layers[i] := TKSPixMap.Create(W, H);
    end;
    try
      // (a) rebuild every layer from tiles, like RedrawLayImgTile does (25x10 tiles per layer)
      start := NowMs;
      for k := 1 to ITER do
        for i := 0 to 8 do
        begin
          layers[i].Clear;
          for ty := 0 to 9 do
            for tx := 0 to 24 do
            begin
              t0 := Random(128);
              layers[i].CopyFrom(tileset, (t0 mod 16) * 24, (t0 div 16) * 24, 24, 24, tx * 24 + 25, ty * 24 + 25);
            end;
        end;
      dur := (NowMs - start) / ITER;
      WriteLn(Format('  rebuild 9 layers from 250 tiles each: %.2f ms per room', [dur]));

      // (b) composite 9 layers onto the room image, like RecomposeRoomImg
      start := NowMs;
      for k := 1 to ITER do
      begin
        room.Fill($FF7F7F7F);
        for i := 0 to 8 do
          room.BlendFrom(layers[Order[i]], 0, 0, W, H, 0, 0);
      end;
      dur := (NowMs - start) / ITER;
      WriteLn(Format('  composite 9 layers 650x290:           %.2f ms per room', [dur]));
      Check(room.GuardIntact, 'benchmark guard');
    finally
      for i := 0 to 8 do layers[i].Free;
    end;
  finally
    room.Free;
    tileset.Free;
  end;
end;

begin
  Randomize;
  WriteLn('uKSPixMap tests');
  TestBlendMath;
  TestBlitFuzz;
  TestTileFillKey;
  TestZeroInit;
  Benchmark;
  WriteLn(Format('%d checks, %d failures', [Checks, Failures]));
  if Failures > 0 then Halt(1);
end.
