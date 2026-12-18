unit ufrmLevelMerger;

{$I ksdefs.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  ComCtrls, uKSRoomView, uKSMapView, uKSLog, udlgInstalledLevelList,
  uKSRepresentations, udlgDuplicateRooms, uKSAssetImport, IniFiles, uKSFiles;

type

  { TForm1 }

  TKSLevels = array [1..2] of TKSLevel;
  TKSRoomViews = array [1..2] of TKSRoomView;
  TKSMapViews = array [1..2] of TKSMapView;

  TForm1 = class(TForm)
    btnSave: TButton;
    btnOpenLevel2: TButton;
    btnSelLevel1Path: TButton;
    btnSelLevel2Path: TButton;
    btnSelKSDir: TButton;
    btnOpenLevel1: TButton;
    btnDupl: TButton;
    btnText: TButton;
    edLevel1Path: TEdit;
    edLevel2Path: TEdit;
    edKSPath: TEdit;
    lProgress: TLabel;
    mvLevel1: TKSMapView;
    mvLevel2: TKSMapView;
    pbMain: TProgressBar;
    pProgress: TPanel;
    rv1: TKSRoomView;
    rv2: TKSRoomView;
    mLog: TMemo;
    procedure btnDuplClick(Sender: TObject);
    procedure btnOpenLevel1Click(Sender: TObject);
    procedure btnOpenLevel2Click(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    procedure btnSelKSDirClick(Sender: TObject);
    procedure btnSelLevel1PathClick(Sender: TObject);
    procedure btnSelLevel2PathClick(Sender: TObject);
    procedure btnTextClick(Sender: TObject);
    procedure edKSPathChange(Sender: TObject);
    procedure edLevel1PathChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure mvLevel1GoToRoom(Sender: TObject; iX, iY: integer);
    procedure mvLevel1MouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure mvLevel2GoToRoom(Sender: TObject; iX, iY: integer);
    procedure mvLevel2MouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure mvLevel2RoomSelectionChanged(Sender: TObject);
  private
    fKSDir: string;
    gLog: TKSLog;
    fLevels: TKSLevels;
    fMapViews: TKSMapViews;
    fRoomViews: TKSRoomViews;
    fImporter: TKSAssetImporter;   // assets of the merged rooms, copied when the target is saved
    procedure FinitProgress();
    procedure InitProgress(iMsg: string);
    function Join(): boolean;
    procedure OnLoadProgress(Sender: TObject; iCurrent, iMax: integer;
      iMessage: string);
    procedure OnLogUpdate(Sender: TObject);
    function SelectLevel(ACaption: string; out ALevelPath: string): boolean;
    function OpenLevel(ALevelNo: integer; ALevelFile: string): boolean;
    procedure GoToRoom(LevelNo: integer; XPos: integer; YPos: integer);
  public

  end;

var
  Form1: TForm1;

implementation

{$IFDEF KS_LCL}
{$R *.lfm}
{$ELSE}
{$R *.dfm}
{$ENDIF}

{ TForm1 }

procedure TForm1.InitProgress(iMsg: string);
begin
	pbMain.Position := 0;
	lProgress.Caption := iMsg;
	pProgress.Visible := True;
	Screen.Cursor := crHourGlass;
end;

procedure TForm1.FinitProgress();
begin
	Screen.Cursor := crDefault;
	pProgress.Visible := False;
end;

procedure TForm1.OnLoadProgress(Sender: TObject; iCurrent, iMax: integer; iMessage: string);
begin
	pbMain.Max := iMax;
	pbMain.Position := iCurrent;
	lProgress.Caption := 'Loading level...'#13#10 + iMessage;
	pbMain.Update();
	lProgress.Update();
        mLog.Update();
end;

procedure TForm1.btnSelKSDirClick(Sender: TObject);
var
  dlgOpen: TOpenDialog;
  aIni: TIniFile;
begin
  dlgOpen := TOpenDialog.Create(Self);
  try
    dlgOpen.InitialDir := edKSPath.Text;
    dlgOpen.Title := 'Where is your Knytt Stories exe:';
    {$IFDEF KS_WINDOWS}dlgOpen.Filter := 'Knytt Stories Executable|Knytt Stories*.exe';{$ENDIF}
    if (dlgOpen.Execute()) then
    begin
      fKSDir := IncludeTrailingPathDelimiter(ExtractFilePath(dlgOpen.Filename));
      gLog.Log(LOG_INFO, 'Knytt Stories directory set to "' + fKSDir + '"');
      aIni:=TIniFile.Create(IncludeTrailingPathDelimiter(ExtractFileDir(Application.ExeName))+'Settings.ini');
      aIni.WriteString('Main','KSDir',fKSDir);
      aIni.Free;
    end
    else
    begin
      gLog.Log(LOG_WARNING, 'Knytt Stories directory not set by user');
    end;
  finally
    dlgOpen.Free();
  end;
  edKSPath.Text := fKSDir;
end;

procedure TForm1.btnOpenLevel1Click(Sender: TObject);
begin
  OpenLevel(1,IncludeTrailingPathDelimiter(edLevel1Path.Text) + 'Map.bin');
end;

procedure TForm1.btnOpenLevel2Click(Sender: TObject);
begin
  OpenLevel(2,IncludeTrailingPathDelimiter(edLevel2Path.Text) + 'Map.bin');
end;

procedure TForm1.btnSaveClick(Sender: TObject);
var
  aLevelDir: string;
  aMapFile: string;
  aWorldFile: string;
  aBackupMap: string;
  aBackupWorld: string;
  i: integer;
  aCopied: integer;
begin
  if not Assigned(fLevels[2]) then
  begin
    Exit;
  end;
  aLevelDir:=IncludeTrailingPathDelimiter(edLevel2Path.Text);
  aMapFile:=aLevelDir + 'Map.bin';
  aWorldFile:=aLevelDir + 'World.ini';

  // free backup names: MapM<i>.bin / WorldM<i>.ini; the number has to grow, or this never ends
  i:=0;
  repeat
    aBackupMap:=aLevelDir + 'MapM'+IntToStr(i)+'.bin';
    aBackupWorld:=aLevelDir + 'WorldM'+IntToStr(i)+'.ini';
    if not (FileExists(aBackupMap) or FileExists(aBackupWorld)) then
    begin
      Break;
    end;
    Inc(i);
  until False;

  try
    if FileExists(aMapFile) then
    begin
      if not KSCopyFile(aMapFile,aBackupMap,false) then
      begin
        raise Exception.Create('Cannot back up ' + aMapFile);
      end;
    end;
    if FileExists(aWorldFile) then
    begin
      if not KSCopyFile(aWorldFile,aBackupWorld,false) then
      begin
        raise Exception.Create('Cannot back up ' + aWorldFile);
      end;
    end;

    // assets first: if copying them fails, Map.bin still is the old one and nothing refers to missing files
    aCopied:=0;
    if Assigned(fImporter) then
    begin
      aCopied:=fImporter.Commit();
      gLog.Log(LOG_INFO, 'Assets copied into the target level: ' + IntToStr(aCopied));
    end;

    fLevels[2].SaveToFile(aMapFile);
    gLog.Log(LOG_INFO, 'Level saved to "' + aMapFile + '", backup: "' + aBackupMap + '"');
  except
    on e: Exception do
    begin
      gLog.Log(LOG_ERROR, 'Saving failed: ' + e.Message);
      ShowMessage('The level was NOT saved: ' + e.Message);
    end;
  end;
end;



function TForm1.Join(): boolean;
var
	dlg: TdlgDuplicateRooms;
	Sel: TList;
	i: integer;
begin
	result:=false;
	if not (Assigned(fLevels[1]) and Assigned(fLevels[2])) then
	begin
		ShowMessage('Both levels have to be opened first.');
		Exit;
	end;

	// a fresh importer per merge; it only plans, the files are copied when the target is saved
	FreeAndNil(fImporter);
	fImporter := TKSAssetImporter.Create(fLevels[1], fLevels[2], fKSDir);

	dlg := TdlgDuplicateRooms.Create(Application, fLevels[1], fLevels[2]);
	try
          dlg.AssetImporter := fImporter;
          Sel:=mvLevel1.Selection;
          dlg.MapView.GoToCoord(mvLevel1.XPos, mvLevel1.YPos);
          dlg.MapView.Selection.Assign(Sel);
          result:=dlg.ShowModal() = mrOK;
          if result and dlg.AssetsImported then
          begin
            for i:=0 to fImporter.Report.Count-1 do
            begin
              gLog.Log(LOG_INFO, 'Assets: ' + fImporter.Report[i]);
            end;
          end
          else
          begin
            // nothing to import: cancelled, or the user switched "Import assets" off
            FreeAndNil(fImporter);
          end;
	finally
          dlg.Free();
	end;
end;

procedure TForm1.btnDuplClick(Sender: TObject);
begin
        Join();
end;

procedure TForm1.btnSelLevel1PathClick(Sender: TObject);
var
  aPath: string;
begin

  if SelectLevel('Select level 1',aPath) then
  begin
    edLevel1Path.Text := aPath;
  end;
end;

procedure TForm1.btnSelLevel2PathClick(Sender: TObject);
var
  aPath: string;
begin
  if SelectLevel('Select level 2',aPath) then
  begin
    edLevel2Path.Text := aPath;
  end;
end;

procedure TForm1.btnTextClick(Sender: TObject);
var
  room: TKSRoom;
  i,j,k: integer;
  aStr: string;
  aList: TStringList;
begin
  room:=fRoomViews[1].Room;

  aList:=TStringList.Create;
  for k := 0 to 3 do
  begin
    aList.Add('Layer '+IntToStr(k));
    for i := 0 to 9 do
    begin
      aStr:='';
      for j := 0 to 23 do
      begin
        aStr:=aStr+IntToStr(room.Data.Tile[k].Tile[i,j]);
        if j<23 then
        begin
          aStr:=aStr+#9;
        end;
      end;
      aList.Add(aStr);
    end;
  end;

  for k := 4 to 7 do
  begin
    aList.Add('Layer '+IntToStr(k));
    for i := 0 to 9 do
    begin
      aStr:='';
      for j := 0 to 23 do
      begin
        aStr:=aStr+IntToStr(room.Data.Obj[k].Bank[i,j])+':'+IntToStr(room.Data.Obj[k].Obj[i,j]);
        if j<23 then
        begin
          aStr:=aStr+#9;
        end;
      end;
      aList.Add(aStr);
    end;
  end;

  //aList.SaveToFile('d:\debug\out.txt');
  aList.Free;
end;

procedure TForm1.edKSPathChange(Sender: TObject);
begin
  fKSDir := IncludeTrailingPathDelimiter(edKSPath.Text);
end;

procedure TForm1.edLevel1PathChange(Sender: TObject);
begin

end;

procedure TForm1.FormCreate(Sender: TObject);
var
  aIni: TIniFile;
  aPath: string;
begin
  aIni:=TIniFile.Create(IncludeTrailingPathDelimiter(ExtractFileDir(Application.ExeName))+'Settings.ini');
  edKSPath.Text:=aIni.ReadString('Main','KSDir','');

  aIni.Free;

  gLog := TKSLog.Create(LOG_INFO);
  gLog.OnUpdate.Add(OnLogUpdate);

  fMapViews[1]:=mvLevel1;
  fMapViews[2]:=mvLevel2;

  fRoomViews[1]:=rv1;
  fRoomViews[2]:=rv2;

  if not DirectoryExists(edKSPath.Text+'Worlds') then
  begin
       btnSelKSDir.Click;
  end;

  edKSPathChange(nil);

  if (ParamStr(1) <> '') then
  begin
    edKsPath.Text:=ExtractFilePath(ExcludeTrailingPathDelimiter(ExtractFilePath(ExcludeTrailingPathDelimiter(ParamStr(1)))));
    edLevel2Path.Text:=ParamStr(1);
  end
  else
  begin
    if SelectLevel('First select level you want to edit',aPath) then
    begin
      edLevel2Path.Text := aPath;
    end
    else
    begin
      Application.Terminate;
      Exit;
    end;
  end;

  if edLevel2Path.Text = '' then
  begin
    Application.Terminate;
    Exit;
  end;

  btnOpenLevel2.Click;

  if SelectLevel('Select level you want to merge',aPath) then
  begin
    edLevel1Path.Text := aPath;
  end
  else
  begin
    Application.Terminate;
    Exit;
  end;

  if KSSameFileName(ExcludeTrailingPathDelimiter(edLevel1Path.Text), ExcludeTrailingPathDelimiter(edLevel2Path.Text)) then
  begin
    ShowMessage('The level to merge and the level to merge it into are the same level. Use "Duplicate rooms" in the editor for that.');
    Application.Terminate;
    Exit;
  end;

  btnOpenLevel1.Click;
  if Join() then
  begin
       ShowMessage('Level was merged. Reload it the editor to show changes.');
       btnSave.Click;
  end;
  Application.Terminate;

end;

procedure TForm1.FormDestroy(Sender: TObject);
var
  i: integer;
begin
  FreeAndNil(fImporter);
  for i:=Low(fLevels) to High(fLevels) do
  begin
    if Assigned(fLevels[i]) then
    begin
      fLevels[i].Free;
    end;
  end;
  gLog.Free;
end;

procedure TForm1.FormShow(Sender: TObject);
begin
end;

procedure TForm1.mvLevel1GoToRoom(Sender: TObject; iX, iY: integer);
begin
  GotoRoom(1, iX, iY);
end;

procedure TForm1.mvLevel1MouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if Button = mbRight then
  begin
    mvLevel1.ClearSelection;
  end;
end;

procedure TForm1.mvLevel2GoToRoom(Sender: TObject; iX, iY: integer);
begin
  GotoRoom(2, iX, iY);
end;

procedure TForm1.mvLevel2MouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if Button = mbRight then
  begin
    mvLevel2.ClearSelection;
  end;
end;

procedure TForm1.mvLevel2RoomSelectionChanged(Sender: TObject);
begin

end;

procedure TForm1.OnLogUpdate(Sender: TObject);
begin
  mLog.Lines.AddStrings(gLog.Items);
end;

function TForm1.SelectLevel(ACaption: string; out ALevelPath: string): boolean;
var
  dlg: TdlgInstalledLevelList;
  aResult: integer;
begin
  result:=false;
  ALevelPath:='';
  // open initial level
  dlg := TdlgInstalledLevelList.Create(nil);
  dlg.Caption:=ACaption;
  dlg.KSDir := fKSDir;
  try
    dlg.Caption := ACaption;
    aResult:=dlg.ShowModal();
    case aResult of
      mrKSDirNotFound:
      begin
        gLog.Log(LOG_ERROR, 'KS folder not found.');
      end;

      mrKSDirNoWorlds, mrNoWorldFound:
      begin
        gLog.Log(LOG_ERROR, 'There are no levels installed in the KS folder.');
      end;

      mrCancel:
      begin
        gLog.Log(LOG_INFO, 'No level selected.');
      end;
    end;

    ALevelPath := dlg.Path;
    result:=(aResult = mrOK) and (ALevelPath <> '');
  finally
    dlg.Release();
  end;
end;

function TForm1.OpenLevel(ALevelNo: integer; ALevelFile: string): boolean;
var
  aLevel: TKSLevel;
begin
  uKSRepresentations.gKSDir:=fKSDir;
  aLevel := TKSLevel.Create(gLog);
  InitProgress('Loading level...');
  aLevel.OnProgress := OnLoadProgress;
  result:=false;
  try
    aLevel.LoadFromFile(ALevelFile);
  except
    on e: Exception do
    begin
      aLevel.Free();
      FinitProgress();
      gLog.Log(LOG_ERROR, 'Cannot open level "' + ALevelFile + '": ' + e.Message);
      ShowMessage('Cannot open level "' + ALevelFile + '": ' + e.Message);
      Exit;
    end;
  end;
  FinitProgress();
  if Assigned(fLevels[ALevelNo]) then
  begin
       fLevels[ALevelNo].Free;
  end;
  fLevels[ALevelNo] := aLevel;
  fMapViews[ALevelNo].Level:= aLevel;

  if (aLevel.NumRooms > 0) then
  begin
    fMapViews[ALevelNo].GoToCoord(aLevel.StartRoomX, aLevel.StartRoomY);
    GotoRoom(ALevelNo, aLevel.StartRoomX, aLevel.StartRoomY);
  end;
  result:=true;
end;

procedure TForm1.GoToRoom(LevelNo: integer; XPos: integer; YPos: integer);
var
  aLevel: TKSLevel;
  nr: TKSRoom;
begin
  aLevel := fLevels[LevelNo];

  nr := aLevel.GetRoom(XPos, YPos);
  if not (Assigned(nr)) then
  begin
    Exit;
  end;

  fRoomViews[LevelNo].Room := nr;
end;

end.

