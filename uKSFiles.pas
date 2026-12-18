unit uKSFiles;
{$I ksdefs.inc}

// uKSFiles.pas - the few file and path helpers KSLC needs that are not in the RTL of every compiler
// it builds with. (Free Pascal has ConcatPaths and CopyFile, Delphi 6 has neither.)
//
// Only RTL units are used, so it can be used by the neutral units as well.

interface

uses
	Classes, SysUtils;





// Joins the parts with the path delimiter, no delimiter is doubled and empty parts are skipped:
//   KSConcatPaths(['C:\KS\', 'Data', 'a.png']) = 'C:\KS\Data\a.png'
function KSConcatPaths(const iParts: array of string): string;

// True when both names denote the same file name (case insensitive on Windows). Only compares the text.
function KSSameFileName(const iA, iB: string): Boolean;

// Copies the file contents (not the time stamp). With iFailIfExists = True an existing target is an error.
// Returns True on success.
function KSCopyFile(const iSrc, iDst: string; iFailIfExists: Boolean): Boolean;





implementation

function KSConcatPaths(const iParts: array of string): string;
var
	i: Integer;
	part: string;
begin
	Result := '';
	for i := Low(iParts) to High(iParts) do
	begin
		part := iParts[i];
		if (part = '') then Continue;
		if (Result = '') then
		begin
			Result := part;
			Continue;
		end;
		if (Result[Length(Result)] = PathDelim) then
		begin
			if (part[1] = PathDelim) then
				Result := Result + Copy(part, 2, Length(part))
			else
				Result := Result + part;
		end
		else
		begin
			if (part[1] = PathDelim) then
				Result := Result + part
			else
				Result := Result + PathDelim + part;
		end;
	end;
end;





function KSSameFileName(const iA, iB: string): Boolean;
begin
	Result := (AnsiCompareFileName(iA, iB) = 0);
end;





function KSCopyFile(const iSrc, iDst: string; iFailIfExists: Boolean): Boolean;
var
	src, dst: TFileStream;
begin
	Result := False;
	if (iFailIfExists and FileExists(iDst)) then Exit;
	try
		src := TFileStream.Create(iSrc, fmOpenRead or fmShareDenyWrite);
		try
			dst := TFileStream.Create(iDst, fmCreate);
			try
				if (src.Size > 0) then dst.CopyFrom(src, src.Size);
				Result := True;
			finally
				dst.Free();
			end;
		finally
			src.Free();
		end;
	except
		Result := False;
	end;
end;





end.
