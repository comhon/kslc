program MapRT;

{$mode delphi}

{ Loads the tiles of a Map.bin with TKSLevel.LoadTiles and saves them again with TKSLevel.SaveTiles:
    MapRT <Map.bin> <saved Map.bin>
  It prints "rooms=<number of rooms>" and exits with 3 if the file is refused. When there is a World.ini next to
  the Map.bin it is loaded as well, and the number of lines of every room is printed as "params x<X>y<Y>=<number>";
  see run.sh / check_maprt.py. }

uses
  SysUtils, uKSRepresentations;

var
  level: TKSLevel;
  i: Integer;
begin
  level := TKSLevel.Create(nil);
  try
    level.FileName := ParamStr(1);
    level.LevelDir := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(1)));
    try
      level.LoadTiles();
      if FileExists(level.LevelDir + 'World.ini') then level.LoadEventParams();
    except
      on e: Exception do
      begin
        WriteLn('ERROR: ', e.Message);
        Halt(3);
      end;
    end;
    WriteLn('rooms=', level.NumRooms);
    for i := 0 to level.NumRooms - 1 do
    begin
      if (level.Room[i].EventParams.Count > 0) then
        WriteLn('params x', level.Room[i].XPos, 'y', level.Room[i].YPos, '=', level.Room[i].EventParams.Count);
    end;
    level.FileName := ParamStr(2);
    level.SaveTiles();
  finally
    level.Free;
  end;
end.
