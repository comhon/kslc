program MergeGui;

{$mode delphi}{$H+}

{ Drives the real KSLCMerge flow (ufrmLevelMerger -> level list -> "Duplicate rooms" dialog -> asset question)
  under Xvfb: a timer picks the level to merge, takes screenshots of every dialog and answers them.
    MergeGui <target level dir>             (the level into which the other one is merged)
  Environment:  MERGEGUI_OUT   folder for gui.txt and the screenshots
                MERGEGUI_SRC   folder name (under <KS>/Worlds) of the level that is merged in
                MERGEGUI_MODE  confirm    answer the question of renumbering with "Renumber and copy"
                               back       first answer "Back", then (second OK) "Renumber and copy"
                               noimport   switch "Import assets" off; no question may appear
  The Knytt Stories folder comes from Settings.ini next to this program, see run.sh. }

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Forms, Controls, Classes, SysUtils, StdCtrls, ExtCtrls, ComCtrls, Dialogs, Types,
  Gtk2, Glib2,
  ufrmLevelMerger, udlgInstalledLevelList, udlgDuplicateRooms, udlgRoomView, uKSRepresentations;

type
  TDriver = class
  public
    Timer: TTimer;
    Log: TStringList;
    OutDir, SrcName, Mode: string;
    Total: Integer;
    DupClicks, PlanAnswers, ShotNo: Integer;
    RoomsBefore, NativeAge: Integer;
    constructor Create(const aOut, aSrc, aMode: string);
    procedure Tick(Sender: TObject);
    procedure Shot(const aName: string);
    procedure ClickDupOK(aData: PtrInt);
    procedure HandleList(f: TdlgInstalledLevelList);
    procedure HandleDup(f: TdlgDuplicateRooms);
    procedure HandlePlan(f: TForm);
    function  PlanOpen: Boolean;
    procedure CloseNativeDialogs;
    procedure Done;
  end;

  THandler = class
    procedure OnExc(Sender: TObject; E: Exception);
  end;

var
  Driver: TDriver;

procedure THandler.OnExc(Sender: TObject; E: Exception);
begin
  WriteLn(StdErr, 'EXCEPTION: ', E.ClassName, ': ', E.Message);
  Driver.Log.Add('EXCEPTION ' + E.ClassName + ': ' + E.Message);
  Driver.Done;
  Halt(2);
end;

constructor TDriver.Create(const aOut, aSrc, aMode: string);
begin
  OutDir := aOut;
  SrcName := aSrc;
  Mode := aMode;
  Log := TStringList.Create;
  Timer := TTimer.Create(nil);
  Timer.Interval := 250;
  Timer.OnTimer := Tick;
  Timer.Enabled := True;
end;

function TDriver.PlanOpen: Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to Screen.FormCount - 1 do
    if Screen.Forms[i].Visible and (Screen.Forms[i].Name = 'dlgAssetPlan') then Result := True;
end;

// ShowMessage / MessageDlg are native GTK message boxes under this widgetset, not forms: answer them here
procedure TDriver.CloseNativeDialogs;
var
  l, p: PGList;
  w: PGtkWidget;
  txt: PChar;
begin
  l := gtk_window_list_toplevels();
  p := l;
  while p <> nil do
  begin
    w := PGtkWidget(p^.data);
    if (w <> nil) and GTK_WIDGET_VISIBLE(w) and GTK_IS_DIALOG(w) then
    begin
      Inc(NativeAge);
      if NativeAge = 1 then
      begin
        txt := nil;
        g_object_get(w, 'text', @txt, nil);
        if txt <> nil then Log.Add('message box: ' + txt) else Log.Add('message box');
      end
      else if NativeAge = 4 then
      begin
        Shot('message-box');
        NativeAge := 0;
        gtk_dialog_response(PGtkDialog(w), GTK_RESPONSE_OK);
      end;
    end;
    p := p^.next;
  end;
  g_list_free(l);
end;

procedure TDriver.Done;
begin
  Log.SaveToFile(OutDir + '/gui.txt');
end;

procedure TDriver.Shot(const aName: string);
var
  i: Integer;
begin
  for i := 1 to 5 do Application.ProcessMessages;
  Inc(ShotNo);
  ExecuteProcess('/usr/bin/import', ['-window', 'root', OutDir + '/' + Format('%d-%s.png', [ShotNo, aName])]);
  Log.Add('shot ' + aName);
end;

procedure TDriver.HandleList(f: TdlgInstalledLevelList);
var
  i: Integer;
  li: TListItem;
begin
  if f.Tag <> 4 then Exit;
  for i := 0 to f.lvWorld.Items.Count - 1 do
  begin
    li := f.lvWorld.Items[i];
    if TWorldDesc(li.Data).DirName = SrcName then
    begin
      f.lvWorld.ItemFocused := li;
      li.Selected := True;
      Log.Add('level list: chose ' + TWorldDesc(li.Data).Path);
      Shot('level-list');
      f.tlOK.Click;
      Exit;
    end;
  end;
  Log.Add('level list: ' + SrcName + ' not found');
  Done;
  Halt(4);
end;

procedure TDriver.ClickDupOK(aData: PtrInt);
begin
  TdlgDuplicateRooms(aData).tlOK.Click;
end;

procedure TDriver.HandleDup(f: TdlgDuplicateRooms);
var
  p: TPoint;
begin
  if f.Tag = 4 then
  begin
    Log.Add(Format('dialog: source rooms %d, target rooms %d, offset %s,%s, import assets visible=%s checked=%s',
      [f.Level.NumRooms, f.Target.NumRooms, f.eOffsetX.Text, f.eOffsetY.Text,
       BoolToStr(f.chbImportAssets.Visible, True), BoolToStr(f.chbImportAssets.Checked, True)]));
    RoomsBefore := f.Target.NumRooms;
    Log.Add(Format('maps: source view at %d,%d size %dx%d visible=%s; target view at %d,%d size %dx%d visible=%s',
      [f.MapView.XPos, f.MapView.YPos, f.MapView.Width, f.MapView.Height, BoolToStr(f.MapView.Visible, True),
       f.MapView2.XPos, f.MapView2.YPos, f.MapView2.Width, f.MapView2.Height, BoolToStr(f.MapView2.Visible, True)]));
    // where the two maps are on the screen, for check_gui.py (it looks at the screenshot)
    p := f.MapView.ClientToScreen(Point(0, 0));
    Log.Add(Format('left map screen rect: %d,%d,%d,%d', [p.X, p.Y, f.MapView.Width, f.MapView.Height]));
    p := f.MapView2.ClientToScreen(Point(0, 0));
    Log.Add(Format('right map screen rect: %d,%d,%d,%d', [p.X, p.Y, f.MapView2.Width, f.MapView2.Height]));
    Shot('merge-dialog');
  end
  else if f.Tag = 6 then
  begin
    f.cbPreview.Checked := True;      // the room preview window
  end
  else if f.Tag = 9 then
  begin
    Shot('merge-dialog-preview');
    f.cbPreview.Checked := False;
    if Mode = 'noimport' then f.chbImportAssets.Checked := False;
  end
  else if (f.Tag >= 11) and (((f.Tag - 11) mod 8) = 0) and (DupClicks < 3) and not PlanOpen then
  begin
    // press OK (again after a "Back")
    Inc(DupClicks);
    Log.Add(Format('dialog: OK pressed (%d), target rooms now %d', [DupClicks, f.Target.NumRooms]));
    Application.QueueAsyncCall(ClickDupOK, PtrInt(f));
  end;
end;

procedure TDriver.HandlePlan(f: TForm);
var
  m: TMemo;
  b: TButton;
  i: Integer;
begin
  if f.Tag <> 4 then Exit;
  m := f.FindComponent('mChanges') as TMemo;
  for i := 0 to m.Lines.Count - 1 do Log.Add('plan change: ' + m.Lines[i]);
  Log.Add('plan files: ' + (f.FindComponent('lblFiles') as TLabel).Caption);
  Shot('asset-question');
  Inc(PlanAnswers);
  if (Mode = 'back') and (PlanAnswers = 1) then
  begin
    Log.Add('plan answer: Back');
    b := f.FindComponent('btnBack') as TButton;
  end
  else
  begin
    Log.Add('plan answer: Renumber and copy');
    b := f.FindComponent('btnOK') as TButton;
  end;
  b.Click;
end;

procedure TDriver.Tick(Sender: TObject);
var
  i: Integer;
  f: TForm;
begin
  Inc(Total);
  if Total > 480 then
  begin
    Log.Add('TIMEOUT');
    Done;
    Halt(3);
  end;
  CloseNativeDialogs;
  for i := 0 to Screen.FormCount - 1 do
  begin
    f := Screen.Forms[i];
    if not f.Visible then Continue;
    f.Tag := f.Tag + 1;
    if f is TdlgInstalledLevelList then HandleList(TdlgInstalledLevelList(f))
    else if f is TdlgDuplicateRooms then HandleDup(TdlgDuplicateRooms(f))
    else if f.Name = 'dlgAssetPlan' then HandlePlan(f)
    else if (f is TdlgRoomView) or (f is TForm1) then
    begin
      // the room preview and the (never shown) main form
    end
    else
    begin
      // anything else is a message box: show it, then close it
      if f.Tag = 1 then Log.Add('other window: ' + f.ClassName + ' "' + f.Caption + '"');
      if f.Tag = 4 then
      begin
        Shot('message-' + f.ClassName);
        f.ModalResult := mrOk;
      end;
    end;
  end;
end;

var
  handler: THandler;
begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Driver := TDriver.Create(GetEnvironmentVariable('MERGEGUI_OUT'), GetEnvironmentVariable('MERGEGUI_SRC'),
    GetEnvironmentVariable('MERGEGUI_MODE'));
  handler := THandler.Create;
  Application.OnException := handler.OnExc;
  try
    Application.CreateForm(TForm1, Form1);        // runs the whole flow, see TForm1.FormCreate
  except
    on E: Exception do
    begin
      Driver.Log.Add('EXCEPTION ' + E.ClassName + ': ' + E.Message);
      Driver.Done;
      Halt(2);
    end;
  end;
  Driver.Log.Add('finished');
  Driver.Done;
end.
