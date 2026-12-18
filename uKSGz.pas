unit uKSGz;
{$I ksdefs.inc}

// uKSGz.pas - read and write gzip files with the API of the original zlib1.dll wrapper
// (ZLib1Dll.pas of the Delphi 6 version of KSLC: gzOpen, gzRead, gzWrite, gzGetc, gzPutc, gzEof,
// gzClose), so the code that loads and saves Map.bin does not care where the gzip support comes from.
//
// Two backends, chosen at compile time:
//   default      - pure Pascal (uKSFlate). Needs nothing: no zlib1.dll, no .obj files, works with
//                  every Delphi from 6 on, with Free Pascal and on 64-bit and mobile targets.
//   KS_GZ_DLL    - the original zlib1.dll, through thirdparty/zlib/ZLib1Dll.pas. Windows only,
//                  the DLL has to sit next to the exe and has to have the same bitness.
//
// Differences from zlib's gz* functions (the pure Pascal backend):
//   - reading decodes the whole file at gzOpen. Map.bin files are small (about 100 kB unpacked).
//     A file that is not gzip is read as it is (zlib does this too).
//   - a damaged file does not make gzOpen fail, as with zlib the first read reports it: gzRead
//     returns -1, gzEof returns 1 (so loops that wait for EOF end) and gzErrorMessage says why.
//   - writing opens (and truncates) the file at gzOpen, collects the data and compresses and writes
//     it in gzClose. gzClose returns 0 when it all went well, a negative number otherwise.
//   - gzEof is true as soon as all the data have been read. (zlib's gzeof may stay false until the
//     next read, which is why the old loops over the records could spin at the end of a file.)

interface

type
	gzFile = Pointer;





// iMode as in zlib: "r" or "w", optionally followed by a compression level digit (and "b" or "f"
// and so on, which are ignored). "a" is not supported. Returns nil when the file cannot be opened.
function gzOpen(const iPath: string; const iMode: string): gzFile;

// Returns the number of bytes read (0 at the end of the file) or -1 for an error.
function gzRead(iFile: gzFile; var oBuf; iLen: Cardinal): Integer;

// Returns the number of bytes written, 0 for an error.
function gzWrite(iFile: gzFile; const iBuf; iLen: Cardinal): Integer;

// Returns the byte (0 .. 255) or -1 at the end of the file / for an error.
function gzGetc(iFile: gzFile): Integer;

// Returns the byte written or -1.
function gzPutc(iFile: gzFile; iChar: Integer): Integer;

// 1 when everything has been read (or when the file is damaged), 0 otherwise.
function gzEof(iFile: gzFile): Integer;

// 0 = ok. Writing: the file is complete only after this returns 0.
function gzClose(iFile: gzFile): Integer;

function gzWriteString(iFile: gzFile; const iString: AnsiString): Integer;

// What went wrong, empty when nothing did. Valid until gzClose.
function gzErrorMessage(iFile: gzFile): string;





implementation

{$IFDEF KS_GZ_DLL}

uses
	ZLib1Dll;





function gzOpen(const iPath: string; const iMode: string): gzFile;
begin
	Result := ZLib1Dll.gzOpen(PAnsiChar(AnsiString(iPath)), PAnsiChar(AnsiString(iMode)));
end;





function gzRead(iFile: gzFile; var oBuf; iLen: Cardinal): Integer;
begin
	Result := ZLib1Dll.gzRead(iFile, oBuf, iLen);
end;





function gzWrite(iFile: gzFile; const iBuf; iLen: Cardinal): Integer;
begin
	Result := ZLib1Dll.gzWrite(iFile, iBuf, iLen);
end;





function gzGetc(iFile: gzFile): Integer;
begin
	Result := ZLib1Dll.gzGetc(iFile);
end;





function gzPutc(iFile: gzFile; iChar: Integer): Integer;
begin
	Result := ZLib1Dll.gzPutc(iFile, iChar);
end;





function gzEof(iFile: gzFile): Integer;
begin
	Result := ZLib1Dll.gzEof(iFile);
end;





function gzClose(iFile: gzFile): Integer;
begin
	Result := ZLib1Dll.gzClose(iFile);
end;





function gzWriteString(iFile: gzFile; const iString: AnsiString): Integer;
begin
	if (Length(iString) = 0) then
		Result := 0
	else
		Result := ZLib1Dll.gzWrite(iFile, iString[1], Length(iString));
end;





function gzErrorMessage(iFile: gzFile): string;
begin
	Result := '';		// zlib1.dll has gzerror(), the original wrapper does not import it
end;





{$ELSE}

uses
	Classes, SysUtils, uKSFlate;

type
	TKSGzHandle = class
	public
		Writing: Boolean;
		Level: Integer;
		Data: TKSBytes;		// reading: the unpacked file; writing: what has been written so far
		Len: Integer;
		Pos: Integer;
		Failed: Boolean;
		ErrMsg: string;
		Stream: TFileStream;		// writing only
		destructor Destroy(); override;
	end;





destructor TKSGzHandle.Destroy();
begin
	Stream.Free();
	inherited Destroy();
end;





function GzOpenRead(const iPath: string; iHandle: TKSGzHandle): Boolean;
var
	fs: TFileStream;
	raw: TKSBytes;
	size: Int64;
begin
	Result := False;
	try
		fs := TFileStream.Create(iPath, fmOpenRead or fmShareDenyWrite);
	except
		Exit;
	end;
	try
		size := fs.Size;
		if (size > 1073741824) then Exit;		// a gzip file of more than 1 GB is certainly not a Map.bin
		SetLength(raw, Integer(size));
		if (size > 0) then fs.ReadBuffer(raw[0], Integer(size));
	except
		fs.Free();
		Exit;
	end;
	fs.Free();

	try
		KSGzipDecode(raw, Length(raw), True, iHandle.Data, iHandle.Len);
	except
		on E: Exception do
		begin
			iHandle.Failed := True;
			iHandle.ErrMsg := E.Message;
			iHandle.Len := 0;
		end;
	end;
	Result := True;
end;





function GzOpenWrite(const iPath: string; iHandle: TKSGzHandle): Boolean;
begin
	Result := False;
	try
		iHandle.Stream := TFileStream.Create(iPath, fmCreate);
		Result := True;
	except
		// leave Stream nil
	end;
end;





function gzOpen(const iPath: string; const iMode: string): gzFile;
var
	h: TKSGzHandle;
	i: Integer;
	reading, writing, ok: Boolean;
begin
	Result := nil;
	reading := False;
	writing := False;
	h := TKSGzHandle.Create();
	h.Level := KS_FLATE_DEFAULT_LEVEL;
	for i := 1 to Length(iMode) do
	begin
		case iMode[i] of
			'r': reading := True;
			'w': writing := True;
			'a':
			begin
				h.Free();
				Exit;
			end;
			'0'..'9': h.Level := Ord(iMode[i]) - Ord('0');
		end;
	end;
	if (reading = writing) then
	begin
		h.Free();
		Exit;
	end;

	h.Writing := writing;
	if (writing) then
		ok := GzOpenWrite(iPath, h)
	else
		ok := GzOpenRead(iPath, h);
	if (not ok) then
	begin
		h.Free();
		Exit;
	end;
	Result := h;
end;





function gzRead(iFile: gzFile; var oBuf; iLen: Cardinal): Integer;
var
	h: TKSGzHandle;
	n: Integer;
begin
	Result := -1;
	if (iFile = nil) then Exit;
	h := TKSGzHandle(iFile);
	if (h.Writing or h.Failed) then Exit;
	n := h.Len - h.Pos;
	if (Int64(iLen) < Int64(n)) then n := Integer(iLen);
	if (n > 0) then
	begin
		Move(h.Data[h.Pos], oBuf, n);
		h.Pos := h.Pos + n;
	end;
	Result := n;
end;





function gzWrite(iFile: gzFile; const iBuf; iLen: Cardinal): Integer;
var
	h: TKSGzHandle;
	need: Int64;
begin
	Result := 0;
	if (iFile = nil) then Exit;
	h := TKSGzHandle(iFile);
	if ((not h.Writing) or h.Failed) then Exit;
	if (iLen = 0) then Exit;
	need := Int64(h.Len) + Int64(iLen);
	if (need > 1073741824) then
	begin
		h.Failed := True;
		h.ErrMsg := 'gzip: output too large';
		Exit;
	end;
	if (Integer(need) > Length(h.Data)) then
	begin
		if (Integer(need) < Length(h.Data) * 2) then need := Length(h.Data) * 2;
		if (need < 4096) then need := 4096;
		SetLength(h.Data, Integer(need));
	end;
	Move(iBuf, h.Data[h.Len], Integer(iLen));
	h.Len := h.Len + Integer(iLen);
	Result := Integer(iLen);
end;





function gzGetc(iFile: gzFile): Integer;
var
	h: TKSGzHandle;
begin
	Result := -1;
	if (iFile = nil) then Exit;
	h := TKSGzHandle(iFile);
	if (h.Writing or h.Failed or (h.Pos >= h.Len)) then Exit;
	Result := h.Data[h.Pos];
	Inc(h.Pos);
end;





function gzPutc(iFile: gzFile; iChar: Integer): Integer;
var
	b: Byte;
begin
	b := Byte(iChar and $FF);
	if (gzWrite(iFile, b, 1) = 1) then
		Result := b
	else
		Result := -1;
end;





function gzEof(iFile: gzFile): Integer;
var
	h: TKSGzHandle;
begin
	Result := 1;
	if (iFile = nil) then Exit;
	h := TKSGzHandle(iFile);
	if (h.Writing) then
		Result := 0
	else if (h.Failed or (h.Pos >= h.Len)) then
		Result := 1
	else
		Result := 0;
end;





function gzClose(iFile: gzFile): Integer;
var
	h: TKSGzHandle;
	enc: TKSBytes;
	encLen: Integer;
begin
	Result := -2;		// Z_STREAM_ERROR
	if (iFile = nil) then Exit;
	h := TKSGzHandle(iFile);
	try
		Result := 0;
		if (h.Writing) then
		begin
			if (h.Failed) then
				Result := -1
			else
			begin
				try
					KSGzipEncode(h.Data, h.Len, h.Level, enc, encLen);
					if (encLen > 0) then h.Stream.WriteBuffer(enc[0], encLen);
				except
					Result := -1;
				end;
			end;
		end
		else if (h.Failed) then
			Result := -3;		// Z_DATA_ERROR
	finally
		h.Free();
	end;
end;





function gzWriteString(iFile: gzFile; const iString: AnsiString): Integer;
begin
	if (Length(iString) = 0) then
		Result := 0
	else
		Result := gzWrite(iFile, iString[1], Length(iString));
end;





function gzErrorMessage(iFile: gzFile): string;
begin
	Result := '';
	if (iFile = nil) then Exit;
	Result := TKSGzHandle(iFile).ErrMsg;
end;

{$ENDIF}





end.
