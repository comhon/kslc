program MergeCheck;

{$mode delphi}

{ Merges every room of a source level into a target level with asset import, saves, reloads and
  renders every room of both levels before and after:
    MergeCheck <ks dir> <source level dir> <target level dir> <out dir>
  Run under Xvfb (it needs a widgetset for the real rendering); see run.sh / check_merge.py. }

uses
  Interfaces, Forms, Controls, Classes, SysUtils, Graphics,
  uKSRepresentations, uKSRoomView, uKSAssetImport, uRoomDuplicator;

type
  THandler = class
    procedure OnExc(Sender: TObject; E: Exception);
  end;

procedure THandler.OnExc(Sender: TObject; E: Exception);
begin
  // an LCL exception dialog would wait forever under Xvfb: report and stop instead
  WriteLn(StdErr, 'EXCEPTION: ', E.ClassName, ': ', E.Message);
  DumpExceptionBackTrace(StdErr);
  Halt(2);
end;

var
  ksDir, srcDir, tgtDir, outDir: string;
  info: TStringList;
  handler: THandler;

function LoadLevel(const aDir: string): TKSLevel;
begin
  Result := TKSLevel.Create(nil);
  Result.LoadFromFile(IncludeTrailingPathDelimiter(aDir) + 'Map.bin');
end;

procedure RenderRoom(aLevel: TKSLevel; aRoom: TKSRoom; const aFile: string);
var
  f: TForm;
  rv: TKSRoomView;
  bmp: TBitmap;
  i: Integer;
begin
  f := TForm.CreateNew(Application);
  try
    f.BorderStyle := bsNone;
    rv := TKSRoomView.Create(f);
    rv.Parent := f;
    rv.ShowNeighbors := False;
    rv.Room := aRoom;
    f.ClientWidth := rv.Width;
    f.ClientHeight := rv.Height;
    f.Show;
    for i := 1 to 10 do Application.ProcessMessages;
    bmp := f.GetFormImage;
    try
      bmp.SaveToFile(aFile);
    finally
      bmp.Free;
    end;
  finally
    f.Free;
  end;
end;

procedure RenderAll(aLevel: TKSLevel; const aPrefix: string);
var
  i: Integer;
begin
  for i := 0 to aLevel.NumRooms - 1 do
    RenderRoom(aLevel, aLevel.Room[i],
      Format('%s/%s_%d_%d.png', [outDir, aPrefix, aLevel.Room[i].XPos, aLevel.Room[i].YPos]));
end;

procedure DumpRooms(aLevel: TKSLevel; const aTag: string);
var
  i: Integer;
  r: TKSRoom;
begin
  for i := 0 to aLevel.NumRooms - 1 do
  begin
    r := aLevel.Room[i];
    info.Add(Format('%s room %d %d A=%d B=%d bg=%d music=%d ambA=%d ambB=%d',
      [aTag, r.XPos, r.YPos, r.Data.TilesetA, r.Data.TilesetB, r.Data.Background, r.Data.Music,
       r.Data.AtmosA, r.Data.AtmosB]));
  end;
end;

var
  src, tgt, tgt2: TKSLevel;
  imp: TKSAssetImporter;
  dup: TRoomDuplicator;
  sett: TRoomDuplicatorSettings;
  i: Integer;
begin
  Application.Initialize;
  handler := THandler.Create;
  Application.OnException := handler.OnExc;
  ksDir := IncludeTrailingPathDelimiter(ParamStr(1));
  srcDir := ParamStr(2);
  tgtDir := ParamStr(3);
  outDir := ParamStr(4);
  gKSDir := ksDir;
  info := TStringList.Create;

  src := LoadLevel(srcDir);
  tgt := LoadLevel(tgtDir);
  RenderAll(src, 'before_src');
  RenderAll(tgt, 'before_tgt');
  DumpRooms(src, 'src');
  DumpRooms(tgt, 'tgt-before');

  imp := TKSAssetImporter.Create(src, tgt, ksDir);
  dup := TRoomDuplicator.Create(src, tgt, nil, False);
  sett := TRoomDuplicatorSettings.Create;
  try
    dup.AssetImporter := imp;
    dup.Duplicate(0, 2, sett);          // source rooms land two rows below
    for i := 0 to imp.Report.Count - 1 do info.Add('report ' + imp.Report[i]);
    info.Add('pending ' + IntToStr(imp.PendingCount));
    info.Add('copied ' + IntToStr(imp.Commit()));
    tgt.SaveToFile(IncludeTrailingPathDelimiter(tgtDir) + 'Map.bin');
  finally
    sett.Free; dup.Free; imp.Free;
  end;

  // what is on disk now, loaded from scratch
  tgt2 := LoadLevel(tgtDir);
  DumpRooms(tgt2, 'tgt-after');
  RenderAll(tgt2, 'after_tgt');
  info.SaveToFile(outDir + '/merge.txt');
  WriteLn(info.Text);
  tgt2.Free; tgt.Free; src.Free; info.Free;
end.
