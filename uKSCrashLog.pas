
unit uKSCrashLog;

{$I ksdefs.inc}

// Logs the exceptions that nobody handled into the Log tab: the class, the message, the address and,
// where the compiler can tell, the call stack. It is the same in Delphi and in Lazarus and needs no
// extra library. JCL (KS_JCL, KS_JCL2) and madExcept are optional additions beside it, see BUILD-DELPHI.md.
// Define KS_NO_CRASHLOG to switch it off (InstallCrashLog then does nothing).

interface

uses
	SysUtils,
	uKSLog;





// Writes iExc into iLog. Call it from an except block: the address and the call stack
// belong to the exception that is being handled.
procedure LogException(iLog: TKSLog; iExc: Exception);

// Makes the exceptions that reach the message loop of the application go through LogException
// and then shows them the way the default handler does. Call it once, after the log exists.
procedure InstallCrashLog(iLog: TKSLog);





implementation

uses
	Classes,
	Forms;





type
	TCrashLogHook = class
	public
		Log: TKSLog;

		procedure OnException(Sender: TObject; E: Exception);
	end;





var
	gHook: TCrashLogHook = nil;





procedure LogException(iLog: TKSLog; iExc: Exception);
{$IFDEF KS_FPC}
var
	i: integer;
	frames: PCodePointer;
{$ENDIF}
begin
	if (iLog = nil) then
	begin
		Exit;
	end;
	iLog.Log(LOG_FATAL, 'Unhandled exception');
	iLog.AddIndent();
	try
		if (iExc <> nil) then
		begin
			iLog.Log(LOG_FATAL, iExc.ClassName + ': ' + iExc.Message);
		end;
		iLog.Log(LOG_FATAL, Format('Address: %p', [ExceptAddr]));
		{$IFDEF KS_FPC}
		// Free Pascal gives a call stack of its own; it has line numbers when the program is built with debug info
		iLog.Log(LOG_FATAL, 'Call stack:');
		iLog.AddIndent();
		try
			iLog.Log(LOG_FATAL, BackTraceStrFunc(ExceptAddr));
			frames := ExceptFrames;
			for i := 0 to ExceptFrameCount - 1 do
			begin
				iLog.Log(LOG_FATAL, BackTraceStrFunc(frames[i]));
			end;
		finally
			iLog.DelIndent();
		end;
		{$ENDIF}
	finally
		iLog.DelIndent();
	end;
	iLog.Update();
end;





procedure TCrashLogHook.OnException(Sender: TObject; E: Exception);
begin
	if (E is EAbort) then
	begin
		Exit;
	end;
	try
		LogException(Log, E);
	except
		// a failing log must not hide the exception that is being reported
	end;
	Application.ShowException(E);
end;





procedure InstallCrashLog(iLog: TKSLog);
begin
	{$IFNDEF KS_NO_CRASHLOG}
	if (gHook = nil) then
	begin
		gHook := TCrashLogHook.Create();
	end;
	gHook.Log := iLog;
	Application.OnException := gHook.OnException;
	{$ENDIF}
end;





initialization

finalization
	if (gHook <> nil) then
	begin
		Application.OnException := nil;
		gHook.Free();
		gHook := nil;
	end;

end.
