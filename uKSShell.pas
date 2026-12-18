unit uKSShell;
{$I ksdefs.inc}

// uKSShell.pas - the two things KSLC asks the operating system to do: open a web page in the
// browser and start the game. Lazarus has LCLIntf.OpenURL and TProcess for that, Delphi has ShellExecute.

interface

// Opens the address in the default browser. Returns False when it could not be started.
function KSOpenURL(const iURL: string): Boolean;

// Starts a program and does not wait for it. The arguments are passed one by one (Lazarus) or
// joined with spaces, quoted when needed (Delphi on Windows). Raises an exception when the program cannot be started.
procedure KSRunProgram(const iExe: string; const iArgs: array of string; const iStartDir: string);





implementation

uses
	SysUtils,
	{$IFDEF KS_FPC}
	Classes, LCLIntf, Process;
	{$ELSE}
	{$IFDEF KS_WINDOWS}
	Windows, ShellAPI;
	{$ELSE}
	Classes;
	{$ENDIF}
	{$ENDIF}





{$IFDEF KS_FPC}

function KSOpenURL(const iURL: string): Boolean;
begin
	Result := OpenURL(iURL);
end;





procedure KSRunProgram(const iExe: string; const iArgs: array of string; const iStartDir: string);
var
	proc: TProcess;
	i: Integer;
begin
	proc := TProcess.Create(nil);
	try
		proc.Executable := iExe;
		for i := Low(iArgs) to High(iArgs) do
		begin
			proc.Parameters.Add(iArgs[i]);
		end;
		proc.CurrentDirectory := iStartDir;
		proc.Execute();
	finally
		proc.Free();
	end;
end;

{$ELSE}
{$IFDEF KS_WINDOWS}

function KSOpenURL(const iURL: string): Boolean;
begin
	Result := (ShellExecute(0, 'open', PChar(iURL), nil, nil, SW_SHOWNORMAL) > 32);
end;





procedure KSRunProgram(const iExe: string; const iArgs: array of string; const iStartDir: string);
var
	params: string;
	i: Integer;
	dir: PChar;
begin
	params := '';
	for i := Low(iArgs) to High(iArgs) do
	begin
		if (params <> '') then params := params + ' ';
		if (Pos(' ', iArgs[i]) > 0) then
			params := params + '"' + iArgs[i] + '"'
		else
			params := params + iArgs[i];
	end;
	dir := nil;
	if (iStartDir <> '') then dir := PChar(iStartDir);
	if (ShellExecute(0, 'open', PChar(iExe), PChar(params), dir, SW_SHOWNORMAL) <= 32) then
	begin
		raise Exception.Create('Cannot start "' + iExe + '"');
	end;
end;

{$ELSE}

function KSOpenURL(const iURL: string): Boolean;
begin
	Result := False;		// no browser launching on this platform yet
end;





procedure KSRunProgram(const iExe: string; const iArgs: array of string; const iStartDir: string);
begin
	raise Exception.Create('Starting programs is not supported on this platform');
end;

{$ENDIF}
{$ENDIF}





end.
