program KSGzTest;
{$APPTYPE CONSOLE}
{$I ksdefs.inc}

// Tests of uKSFlate / uKSGz (the pure Pascal gzip that replaces zlib1.dll and FPC's gzio).
//
// Build (Free Pascal):  fpc -Mdelphi -dKS_CHECKS -Fi../.. -Fu../.. KSGzTest.pas
// Build (Delphi):       dcc32 -DKS_CHECKS -I..\.. -U..\.. KSGzTest.pas
// (run.sh does the first one and also runs check_gz.py)
//
// Without parameters it runs the self tests: round trips of many kinds of data at all compression
// levels, damaged input (must end in EKSFlate, never in a crash), the gz* file API.
//
// With parameters it works as a command line gzip, which check_gz.py uses to compare
// the result with Python's zlib and with real Map.bin files:
//   KSGzTest decode <in.gz> <out.raw>
//   KSGzTest encode <level 0..9> <in.raw> <out.gz>

uses
	SysUtils, Classes, uKSFlate, uKSGz;

var
	gChecks: Integer = 0;
	gFails: Integer = 0;
	gSeed: Cardinal = 12345;





procedure Check(iCond: Boolean; const iMsg: string);
begin
	Inc(gChecks);
	if (not iCond) then
	begin
		Inc(gFails);
		WriteLn('FAIL: ', iMsg);
	end;
end;





function NextRnd(): Cardinal;
begin
	gSeed := gSeed * 1664525 + 1013904223;
	Result := gSeed shr 8;
end;





function LoadFile(const iPath: string): TKSBytes;
var
	fs: TFileStream;
begin
	fs := TFileStream.Create(iPath, fmOpenRead or fmShareDenyWrite);
	try
		SetLength(Result, fs.Size);
		if (fs.Size > 0) then fs.ReadBuffer(Result[0], fs.Size);
	finally
		fs.Free();
	end;
end;





procedure SaveFile(const iPath: string; const iData: TKSBytes; iLen: Integer);
var
	fs: TFileStream;
begin
	fs := TFileStream.Create(iPath, fmCreate);
	try
		if (iLen > 0) then fs.WriteBuffer(iData[0], iLen);
	finally
		fs.Free();
	end;
end;





function SameBytes(const iA: TKSBytes; iALen: Integer; const iB: TKSBytes; iBLen: Integer): Boolean;
var
	i: Integer;
begin
	Result := False;
	if (iALen <> iBLen) then Exit;
	for i := 0 to iALen - 1 do
	begin
		if (iA[i] <> iB[i]) then Exit;
	end;
	Result := True;
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// Test data

const
	KIND_COUNT = 8;
	Words: array[0..9] of string = ('knytt', 'room', 'tile ', 'warp', 'shift ', 'the ', 'Map.bin', ' ', 'x', 'y');

function MakeData(iKind, iLen: Integer): TKSBytes;
var
	i, j, k, w: Integer;
	s: string;
begin
	SetLength(Result, iLen);
	case iKind of
		0:	// zeros
			for i := 0 to iLen - 1 do Result[i] := 0;
		1:	// random, nothing to compress
			for i := 0 to iLen - 1 do Result[i] := Byte(NextRnd());
		2:	// text from a small vocabulary
			begin
				i := 0;
				while (i < iLen) do
				begin
					s := Words[NextRnd() mod 10];
					for j := 1 to Length(s) do
					begin
						if (i < iLen) then Result[i] := Ord(s[j]);
						Inc(i);
					end;
				end;
			end;
		3:	// short period
			for i := 0 to iLen - 1 do Result[i] := Byte((i mod 7) * 3);
		4:	// room records like in Map.bin: a header and low-entropy tile data
			begin
				i := 0;
				while (i < iLen) do
				begin
					s := 'x' + IntToStr(1000 + NextRnd() mod 8) + 'y' + IntToStr(1000 + NextRnd() mod 8);
					for j := 1 to Length(s) do
					begin
						if (i < iLen) then Result[i] := Ord(s[j]);
						Inc(i);
					end;
					for k := 0 to 3005 do
					begin
						if (i < iLen) then
						begin
							if ((NextRnd() mod 5) = 0) then
								Result[i] := Byte(NextRnd() mod 40)
							else
								Result[i] := 0;
						end;
						Inc(i);
					end;
				end;
			end;
		5:	// the same random 32 kB twice: the second copy is exactly 32768 bytes back, the farthest match
			for i := 0 to iLen - 1 do
			begin
				if (i < 32768) then
					Result[i] := Byte(NextRnd())
				else
					Result[i] := Result[i - 32768];
			end;
		6:	// runs of random length and value (long matches, 258 limit)
			begin
				i := 0;
				while (i < iLen) do
				begin
					w := NextRnd() mod 700;
					k := NextRnd() mod 3;
					for j := 1 to w do
					begin
						if (i < iLen) then Result[i] := Byte(k * 100);
						Inc(i);
					end;
					if (i < iLen) then Result[i] := Byte(NextRnd());
					Inc(i);
				end;
			end;
		7:	// biased random bytes: many different symbols, skewed frequencies (long Huffman codes)
			for i := 0 to iLen - 1 do
			begin
				w := Integer(NextRnd() mod 65536);
				k := 0;
				while ((w > 0) and (k < 255)) do
				begin
					w := w shr 1;
					Inc(k);
				end;
				Result[i] := Byte(k * 16 + Integer(NextRnd() mod 16));
			end;
	end;
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// Tests

procedure TestRoundTrips();
const
	Sizes: array[0..19] of Integer = (0, 1, 2, 3, 4, 5, 10, 100, 257, 258, 259, 1000, 32767, 32768, 32769, 65535, 65536, 65537, 100000, 300000);
	Levels: array[0..5] of Integer = (0, 1, 3, 6, 8, 9);
var
	si, kind, li, level: Integer;
	data, enc, dec, raw: TKSBytes;
	encLen, decLen, rawLen, used: Integer;
	msg: string;
begin
	for si := 0 to High(Sizes) do
	begin
		for kind := 0 to KIND_COUNT - 1 do
		begin
			data := MakeData(kind, Sizes[si]);
			for li := 0 to High(Levels) do
			begin
				level := Levels[li];
				msg := Format('size %d kind %d level %d', [Sizes[si], kind, level]);
				try
					KSGzipEncode(data, Sizes[si], level, enc, encLen);
					Check(KSIsGzip(enc, encLen), 'gzip magic, ' + msg);
					KSGzipDecode(enc, encLen, False, dec, decLen);
					Check(SameBytes(data, Sizes[si], dec, decLen), 'gzip round trip, ' + msg);

					KSDeflateRaw(data, Sizes[si], level, raw, rawLen);
					KSInflateRaw(raw, 0, rawLen, 0, dec, decLen, used);
					Check(SameBytes(data, Sizes[si], dec, decLen), 'raw round trip, ' + msg);
					Check(used = rawLen, 'raw stream length, ' + msg);
				except
					on E: Exception do Check(False, msg + ': ' + E.ClassName + ' ' + E.Message);
				end;
			end;
		end;
	end;
end;





procedure TestRatio();
var
	data, enc: TKSBytes;
	encLen: Integer;
begin
	data := MakeData(0, 100000);
	KSGzipEncode(data, 100000, 6, enc, encLen);
	Check(encLen < 300, Format('zeros compress well (%d bytes)', [encLen]));
	data := MakeData(1, 100000);
	KSGzipEncode(data, 100000, 6, enc, encLen);
	Check(encLen < 100000 + 100, Format('random data is stored, not inflated much (%d bytes)', [encLen]));
	data := MakeData(4, 200000);
	KSGzipEncode(data, 200000, 6, enc, encLen);
	Check(encLen < 200000 div 3, Format('Map.bin like data shrinks (%d bytes)', [encLen]));
end;





// Damaged input has to end in EKSFlate (or in a clean decode), never in anything else
procedure TestFuzz();
var
	data, enc, bad, dec: TKSBytes;
	encLen, decLen, iter, pos, k, badLen, rejected, accepted: Integer;
begin
	rejected := 0;
	accepted := 0;
	data := MakeData(4, 20000);
	KSGzipEncode(data, 20000, 6, enc, encLen);
	for iter := 0 to 3999 do
	begin
		SetLength(bad, encLen);
		Move(enc[0], bad[0], encLen);
		badLen := encLen;
		case iter mod 4 of
			0:	// flip a few bits
				for k := 0 to Integer(NextRnd() mod 3) do
				begin
					pos := NextRnd() mod badLen;
					bad[pos] := bad[pos] xor Byte(1 shl (NextRnd() mod 8));
				end;
			1:	// cut it
				badLen := NextRnd() mod badLen;
			2:	// garbage in the deflate body
				begin
					pos := 10 + NextRnd() mod (badLen - 10);
					for k := pos to badLen - 1 do bad[k] := Byte(NextRnd());
				end;
			3:	// a valid header with a random body
				for k := 10 to badLen - 1 do bad[k] := Byte(NextRnd());
		end;
		try
			KSGzipDecode(bad, badLen, False, dec, decLen);
			Inc(accepted);
		except
			on E: EKSFlate do Inc(rejected);
			on E: Exception do Check(False, 'fuzz ' + IntToStr(iter) + ': ' + E.ClassName + ' ' + E.Message);
		end;
	end;
	Check(rejected > 3000, Format('damaged data is rejected (%d of 4000, %d accepted)', [rejected, accepted]));
end;





// Hand made streams for corner cases of the format
procedure TestCornerCases();
var
	src, dec, two: TKSBytes;
	decLen, used: Integer;
begin
	// stored block "abc"
	SetLength(src, 8);
	src[0] := 1; src[1] := 3; src[2] := 0; src[3] := $FC; src[4] := $FF; src[5] := 97; src[6] := 98; src[7] := 99;
	KSInflateRaw(src, 0, 8, 0, dec, decLen, used);
	Check((decLen = 3) and (dec[0] = 97) and (dec[2] = 99) and (used = 8), 'stored block');

	// fixed Huffman block with a single literal "a" and the end of block
	SetLength(src, 4);
	src[0] := $4B; src[1] := $04; src[2] := 0; src[3] := 0;
	KSInflateRaw(src, 0, 3, 0, dec, decLen, used);
	Check((decLen = 1) and (dec[0] = 97), 'fixed block');

	// not gzip: transparent or an error
	SetLength(src, 5);
	src[0] := 104; src[1] := 101; src[2] := 108; src[3] := 108; src[4] := 111;
	KSGzipDecode(src, 5, True, dec, decLen);
	Check((decLen = 5) and (dec[4] = 111), 'transparent read');
	try
		KSGzipDecode(src, 5, False, dec, decLen);
		Check(False, 'not gzip must be an error');
	except
		on E: EKSFlate do Check(True, 'not gzip is an error');
	end;

	// two members after each other are one stream
	src := MakeData(2, 500);
	KSGzipEncode(src, 500, 6, dec, decLen);
	SetLength(two, decLen * 2);
	Move(dec[0], two[0], decLen);
	Move(dec[0], two[decLen], decLen);
	KSGzipDecode(two, decLen * 2, False, dec, used);
	Check(used = 1000, 'two gzip members');
end;





procedure TestFileApi(const iDir: string);
var
	path, path2: string;
	f: gzFile;
	i, n, c: Integer;
	rec: array[0..3005] of Byte;
	back: array[0..3005] of Byte;
	records, headerBytes: Integer;
	raw: TKSBytes;
	s: string;
begin
	path := iDir + 'test_api.gz';

	// write a Map.bin like file
	f := gzOpen(path, 'w9');
	Check(f <> nil, 'gzOpen w');
	Check(gzEof(f) = 0, 'gzEof while writing');
	for i := 0 to 3005 do rec[i] := Byte(i * 7);
	for i := 0 to 49 do
	begin
		s := 'x' + IntToStr(1000 + i) + 'y' + IntToStr(1000 + i div 2) + #0;
		Check(gzWriteString(f, AnsiString(s)) = Length(s), 'gzWriteString');
		Check(gzPutc(f, $BE) = $BE, 'gzPutc');
		Check(gzWrite(f, rec, 3006) = 3006, 'gzWrite');
	end;
	Check(gzClose(f) = 0, 'gzClose after writing');

	// read it back, the way KSLC does: look for records until the end
	f := gzOpen(path, 'r');
	Check(f <> nil, 'gzOpen r');
	records := 0;
	headerBytes := 0;
	while (gzEof(f) = 0) do
	begin
		repeat
			c := gzGetc(f);
			Inc(headerBytes);
		until ((c = $BE) or (c < 0));
		if (c < 0) then Break;
		n := gzRead(f, back, 3006);
		Check(n = 3006, 'gzRead record');
		Check(CompareMem(@back[0], @rec[0], 3006), 'record contents');
		Inc(records);
	end;
	Check(records = 50, Format('50 records read (%d)', [records]));
	Check(gzEof(f) = 1, 'gzEof at the end');
	Check(gzGetc(f) = -1, 'gzGetc at the end');
	Check(gzRead(f, back, 10) = 0, 'gzRead at the end');
	Check(gzErrorMessage(f) = '', 'no error message');
	Check(gzClose(f) = 0, 'gzClose after reading');

	// no such file, no such directory, bad modes
	Check(gzOpen(iDir + 'does_not_exist.gz', 'r') = nil, 'missing file');
	Check(gzOpen(iDir + 'no_such_dir/x.gz', 'w') = nil, 'missing directory');
	Check(gzOpen(path, 'a') = nil, 'append is not supported');
	Check(gzOpen(path, 'rw') = nil, 'r and w together');
	Check(gzOpen(path, '') = nil, 'empty mode');

	// an empty file written and read
	path2 := iDir + 'test_empty.gz';
	f := gzOpen(path2, 'wb6');
	Check(gzClose(f) = 0, 'close empty');
	f := gzOpen(path2, 'rb');
	Check(f <> nil, 'open empty');
	Check(gzEof(f) = 1, 'empty file is at its end');
	Check(gzGetc(f) = -1, 'empty file has no data');
	gzClose(f);

	// not a gzip file: read as it is
	path2 := iDir + 'test_plain.txt';
	SetLength(raw, 11);
	for i := 0 to 10 do raw[i] := Ord('a') + i;
	SaveFile(path2, raw, 11);
	f := gzOpen(path2, 'r');
	Check(f <> nil, 'open plain');
	Check((gzGetc(f) = Ord('a')) and (gzRead(f, back, 100) = 10) and (back[9] = Ord('k')), 'plain file read as it is');
	Check(gzEof(f) = 1, 'plain at its end');
	gzClose(f);

	// damaged file
	raw := LoadFile(path);
	raw[Length(raw) div 2] := raw[Length(raw) div 2] xor $55;
	path2 := iDir + 'test_damaged.gz';
	SaveFile(path2, raw, Length(raw));
	f := gzOpen(path2, 'r');
	Check(f <> nil, 'open damaged');
	Check(gzRead(f, back, 10) = -1, 'read of a damaged file fails');
	Check(gzEof(f) = 1, 'damaged file counts as its end');
	Check(gzErrorMessage(f) <> '', 'damaged file has a message');
	Check(gzClose(f) < 0, 'close of a damaged file reports it');

	// writing can overwrite and the old content is gone
	f := gzOpen(path, 'w');
	gzPutc(f, 65);
	Check(gzClose(f) = 0, 'overwrite');
	f := gzOpen(path, 'r');
	Check((gzGetc(f) = 65) and (gzGetc(f) = -1), 'overwritten file content');
	gzClose(f);

	DeleteFile(iDir + 'test_api.gz');
	DeleteFile(iDir + 'test_empty.gz');
	DeleteFile(iDir + 'test_plain.txt');
	DeleteFile(iDir + 'test_damaged.gz');
end;





procedure RunSelfTests();
var
	dir: string;
	t0: Cardinal;
begin
	{$IFDEF FPC}
	dir := IncludeTrailingPathDelimiter(GetTempDir());
	{$ELSE}
	dir := GetEnvironmentVariable('TEMP');
	if (dir = '') then dir := '.';
	dir := IncludeTrailingPathDelimiter(dir);
	{$ENDIF}
	t0 := GetTickCount();
	TestCornerCases();
	TestRatio();
	TestFileApi(dir);
	TestRoundTrips();
	TestFuzz();
	WriteLn(Format('%d checks, %d failures, %d ms', [gChecks, gFails, Integer(GetTickCount() - t0)]));
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// Command line mode

function CmdDecode(const iIn, iOut: string): Integer;
var
	f: gzFile;
	buf: array[0..65535] of Byte;
	n: Integer;
	fs: TFileStream;
begin
	Result := 1;
	f := gzOpen(iIn, 'r');
	if (f = nil) then
	begin
		WriteLn('cannot open ', iIn);
		Exit;
	end;
	fs := TFileStream.Create(iOut, fmCreate);
	try
		repeat
			n := gzRead(f, buf, SizeOf(buf));
			if (n > 0) then fs.WriteBuffer(buf, n);
		until (n <= 0);
		if (n < 0) then
			WriteLn('read error: ', gzErrorMessage(f))
		else
			Result := 0;
	finally
		fs.Free();
		gzClose(f);
	end;
end;





function CmdEncode(iLevel: Integer; const iIn, iOut: string): Integer;
var
	raw: TKSBytes;
	f: gzFile;
begin
	Result := 1;
	raw := LoadFile(iIn);
	f := gzOpen(iOut, 'w' + IntToStr(iLevel));
	if (f = nil) then
	begin
		WriteLn('cannot create ', iOut);
		Exit;
	end;
	if (Length(raw) > 0) then gzWrite(f, raw[0], Length(raw));
	if (gzClose(f) = 0) then Result := 0;
end;





begin
	try
		if (ParamCount = 0) then
		begin
			RunSelfTests();
			if (gFails > 0) then Halt(1);
		end
		else if ((ParamCount = 3) and (ParamStr(1) = 'decode')) then
			Halt(CmdDecode(ParamStr(2), ParamStr(3)))
		else if ((ParamCount = 4) and (ParamStr(1) = 'encode')) then
			Halt(CmdEncode(StrToInt(ParamStr(2)), ParamStr(3), ParamStr(4)))
		else
		begin
			WriteLn('usage: KSGzTest   |   KSGzTest decode in.gz out.raw   |   KSGzTest encode level in.raw out.gz');
			Halt(2);
		end;
	except
		on E: Exception do
		begin
			WriteLn('EXCEPTION ', E.ClassName, ': ', E.Message);
			Halt(3);
		end;
	end;
end.
