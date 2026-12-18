program RenderCheck;

{$mode delphi}

{ Headless check of the pixmap based renderer:
    RenderCheck <ks dir> <level dir> <plain|neigh|blend> <out.png>
  Loads the synthetic level, shows TKSRoomView in a form and saves what the widget really
  shows (GetFormImage, i.e. after the trip through the widgetset). Run under Xvfb. }

uses
  Interfaces, Forms, Controls, Classes, SysUtils, Graphics, FPImage,
  uKSRepresentations, uKSRoomView;

function RSSKb: Integer;
var
  sl: TStringList;
  i: Integer;
begin
  Result := -1;
  sl := TStringList.Create;
  try
    sl.LoadFromFile('/proc/self/status');
    for i := 0 to sl.Count - 1 do
      if Pos('VmRSS:', sl[i]) = 1 then
        Result := StrToIntDef(Trim(StringReplace(StringReplace(sl[i], 'VmRSS:', '', []), 'kB', '', [])), -1);
  finally
    sl.Free;
  end;
end;

var
  t0, t1: QWord;
  rss0: Integer;
  lvl: TKSLevel;
  f: TForm;
  rv: TKSRoomView;
  bmp: TBitmap;
  mode: string;
  i: Integer;
begin
  Application.Initialize;
  gKSDir := IncludeTrailingPathDelimiter(ParamStr(1));
  mode := ParamStr(3);
  lvl := TKSLevel.Create(nil);
  lvl.LoadFromFile(IncludeTrailingPathDelimiter(ParamStr(2)) + 'Map.bin');
  WriteLn('rooms: ', lvl.NumRooms);

  f := TForm.CreateNew(Application);
  f.BorderStyle := bsNone;
  rv := TKSRoomView.Create(f);
  rv.Parent := f;
  rv.Left := 0;
  rv.Top := 0;
  rv.ShowNeighbors := (mode <> 'plain');
  rv.ObjectBlend := (mode = 'blend');
  rv.Room := lvl.GetRoom(1000, 1000);
  f.ClientWidth := rv.Width;
  f.ClientHeight := rv.Height;
  f.Left := 0;
  f.Top := 0;
  f.Show;
  for i := 1 to 20 do Application.ProcessMessages;

  bmp := f.GetFormImage;
  bmp.SaveToFile(ParamStr(4));
  WriteLn('saved ', ParamStr(4), ' ', bmp.Width, 'x', bmp.Height);

  // repaint repeatedly and resize: no leak, no crash
  for i := 1 to 200 do
  begin
    rv.Invalidate;
    Application.ProcessMessages;
    if (i mod 50 = 0) then rv.ShowNeighbors := not rv.ShowNeighbors;
  end;
  WriteLn('repaint loop ok');

  // full redraw (tiles, objects, background, compose) many times: memory must stay flat
  rv.ShowNeighbors := True;
  t0 := GetTickCount64;
  rss0 := RSSKb;
  for i := 1 to 3000 do
  begin
    lvl.Changed;
    Application.ProcessMessages;
  end;
  t1 := GetTickCount64;
  WriteLn(Format('3000 full redraws: %d ms (%.2f ms each), RSS %d kB -> %d kB',
    [t1 - t0, (t1 - t0) / 3000.0, rss0, RSSKb]));
  bmp.Free;
  f.Free;
  lvl.Free;
end.
