// KSLCMain.inc - the body of the KSLC program (declarations, crash handler, main block).
// Included by KSLC.lpr (Lazarus) and KSLC.dpr (Delphi) after their own uses clause and {$R *.res},
// so that the two project files cannot drift apart.
//
// KS_JCL  (Delphi only): log unhandled exceptions with a stack trace through the JEDI Code Library.
// For Delphi 6 / 7 the old JCL in thirdparty\jcl is enough, newer Delphi needs JCL 2.x.

var
	{$IFDEF KS_JCL}
	gProcessingException: boolean = false;
	{$ENDIF}
	dlgOpen: TOpenDialog;
	dlg: TdlgInstalledLevelList;




{$IFDEF KS_JCL}

// debugging functions using JCL are copied over from SiteFlow

procedure KSLCStackTrace(); stdcall;
var
	sl: TJclStackInfoList;
	s: TStrings;
	i: integer;
begin
	sl := JclCreateStackList(false, 0, nil);		// do not free this object!
	s := TStringList.Create();
	try
		sl.AddToStrings(s, true, true);
		sl := JclCreateStackList(true, 0, nil);		// do not free this object!
		gLog.LogUpd(LOG_FATAL, '--- raw trace ---');
		sl.AddToStrings(s, true, false);
		gLog.LogUpd(LOG_FATAL, 'Stack trace:');
		gLog.AddIndent();
		try
			for i := 0 to s.Count - 1 do
			begin
				gLog.LogUpd(LOG_FATAL, s[i]);
			end;
		finally
			gLog.DelIndent();
		end;
	finally
		s.Free;
	end;
end;





procedure KSLCExceptionNotify(ExceptObj: TObject; ExceptAddr: Pointer; OSException: Boolean);
var
	el: TJclExceptFrameList;
	s: TStringList;
	i: integer;
begin
	if (gProcessingException) then
	begin
		// already processing one exception, re-entry not acceptable, don't cycle!
		Exit;
	end;

	gProcessingException := true;
	try
		gLog.Log(LOG_FATAL, 'KSLCExceptionNotify: exception received!');
		gLog.AddIndent();
		try
			gLog.LogUpd(LOG_FATAL, 'Addr: [' + IntToHex({$IFDEF KS_UNICODE}NativeUInt{$ELSE}Cardinal{$ENDIF}(ExceptAddr), 8) + ']');
			gLog.LogUpd(LOG_FATAL, GetLocationInfoStr(ExceptAddr, True));
			gLog.LogUpd(LOG_FATAL, string(Exception(ExceptObj).ClassName));
			gLog.LogUpd(LOG_FATAL, Exception(ExceptObj).Message);
			el := JclCreateExceptFrameList(0);		// do not free this object!
			s := TStringList.Create();
			try
				el.AddToStrings(s, True);
				gLog.LogUpd(LOG_FATAL, 'Exception Frame trace:');
				gLog.AddIndent();
				try
					for i := 0 to s.Count - 1 do
					begin
						gLog.LogUpd(LOG_FATAL, s[i]);
					end;
				finally
					gLog.DelIndent();
					gLog.LogUpd(LOG_FATAL, 'Exception Frame trace end');
				end;
			finally
				s.Free;
			end;
			KSLCStackTrace();
		finally
			gLog.DelIndent();
			gLog.LogUpd(LOG_FATAL, 'KSLCExceptionNotify end');
		end;

		if (MessageDlg('KSLC has crashed. The author asks that You post the contents of the Log tab at the KSLC bugreport forum.'#13#10#13#10'Would You like to open the KSLC bug forum in a browser now?', mtConfirmation, [mbYes, mbNo], 0) = mrYes) then
		begin
			KSOpenURL('http://xoft.cz/forum');
			if (Assigned(frmMain) and Assigned(frmMain.pcMain) and Assigned(frmMain.tsLog)) then
			begin
				frmMain.pcMain.ActivePage := frmMain.tsLog;
			end;
		end;
	finally
		gProcessingException := false;
	end;
end;

{$ENDIF}




begin
  Application.Initialize();
  InitializeSettings;

	gLog := TKSLog.Create(LOG_INFO);
	gLog.Log(LOG_INFO, 'Initializing');

    {$IFDEF KS_JCL}
        // initialize JCL debugging:
	JclStackTrackingOptions := [stStack, stAllModules, stExceptFrame];
	JclHookExceptions();
	JclAddExceptNotifier(KSLCExceptionNotify);
    {$ENDIF}

	Application.CreateForm(TfrmMain, frmMain);
  Application.CreateForm(TfrmViewPowerups, frmViewPowerups);
  Application.CreateForm(TfrmWallSwimList, frmWallSwimList);
  Application.CreateForm(TfrmShiftList, frmShiftList);
  Application.CreateForm(TfrmShiftsToHere, frmShiftsToHere);
  if (gKSDir = '') then
	begin
		gLog.Log(LOG_WARNING, 'Knytt Stories directory not set, asking the user');
		dlgOpen := TOpenDialog.Create(frmMain);
		try
			dlgOpen.InitialDir := '.';
			dlgOpen.Title := 'Where is your Knytt Stories exe:';
			{$IFDEF KS_WINDOWS}
			dlgOpen.Filter := 'Knytt Stories Executable|Knytt Stories.exe';
			{$ENDIF}
			if (dlgOpen.Execute()) then
			begin
				gKSDir := IncludeTrailingPathDelimiter(ExtractFilePath(dlgOpen.Filename));
				gLog.Log(LOG_INFO, 'Knytt Stories directory set to "' + gKSDir + '"');
			end
			else
			begin
				gLog.Log(LOG_WARNING, 'Knytt Stories directory not set by user');
			end;
		finally
			dlgOpen.Free();
		end;
		frmMain.Show();
		frmMain.BringToFront();
		Application.BringToFront();
	end;
	gLog.Log(LOG_INFO, 'Knytt Stories directory is "' + gKSDir + '"');
	gLog.Log(LOG_INFO, 'Initialization complete, starting main window');
	gSettings.SetForms();

	// open initial level
	dlg := TdlgInstalledLevelList.Create(nil);
	dlg.KSDir := gKSDir;
	try
		dlg.Caption := 'Open level:';
		case dlg.ShowModal() of
			mrKSDirNotFound:
			begin
				ShowMessage('KS folder not found. Please use View->Settings to set KS folder.'#13#10#13#10'Normal file open will commence now.');
				frmMain.actFileOpenExecute(nil);
				Exit;
			end;

			mrKSDirNoWorlds,mrNoWorldFound:
			begin
				ShowMessage('There are no levels installed in the KS folder. Please use View->Settings to check and set KS folder.'#13#10#13#10'Normal file open will commence now.');
				frmMain.actFileOpenExecute(nil);
				Exit;
			end;

			mrCancel:
			begin
				Exit;
			end;
		end;

		frmMain.OpenFile(dlg.Path + 'Map.bin');
	finally
		dlg.Release();
	end;

	Application.Run();
	gSettings.GetForms();
    FinalizeSettings;
end.
