unit uKSFlate;
{$I ksdefs.inc}

// uKSFlate.pas - deflate / inflate / CRC32 / gzip container in plain Pascal.
//
// Why this exists: the original KSLC used zlib1.dll, the Lazarus port used FPC's gzio and neither
// of them is available on every compiler / platform KSLC should build on (Delphi 6 .. current,
// 32 and 64 bit, Android). This unit has no dependencies except SysUtils and works on all of them.
//
// Written to compile with Delphi 6 and later: no generics, no inline variables, no for-in,
// no pointer arithmetic, no NativeInt / PtrUInt, dynamic arrays only.
//
// Format references: RFC 1951 (deflate), RFC 1952 (gzip). The inflater follows the structure of
// Mark Adler's public "puff" decoder (canonical Huffman decoding from counts and ordered symbols).
// The deflater is a classic LZ77 (hash chains, one step lazy matching) + Huffman coder that picks
// per block the cheapest of stored / fixed / dynamic coding.

interface

uses
	SysUtils;

type
	EKSFlate = class(Exception);

	TKSBytes = array of Byte;

const
	KS_FLATE_DEFAULT_LEVEL = 6;





// CRC-32 (the one gzip uses). Start with 0, feed the data in any number of pieces.
function KSCrc32(iCrc: Cardinal; const iBuf: TKSBytes; iStart, iLen: Integer): Cardinal;

// Raw deflate stream (no zlib or gzip wrapper). iLevel 0 = stored, 1..9 = LZ77 + Huffman.
procedure KSDeflateRaw(const iSrc: TKSBytes; iSrcLen: Integer; iLevel: Integer; var oDest: TKSBytes; out oDestLen: Integer);

// Raw inflate. iStart is the offset of the first deflate byte, iEnd the end of the input.
// oUsed receives the offset of the first byte after the deflate stream. iSizeHint is only used to
// allocate the output at once (0 = unknown).
procedure KSInflateRaw(const iSrc: TKSBytes; iStart, iEnd: Integer; iSizeHint: Integer; var oDest: TKSBytes; out oDestLen: Integer; out oUsed: Integer);

// True if the data starts with the gzip magic number.
function KSIsGzip(const iSrc: TKSBytes; iSrcLen: Integer): Boolean;

// gzip file contents <-> memory. Decode handles concatenated members and the optional header
// fields, and verifies CRC and length. Data that does not start with the gzip magic is copied as it
// is when iTransparent is set (zlib's gzread does the same), otherwise it is an error.
procedure KSGzipDecode(const iSrc: TKSBytes; iSrcLen: Integer; iTransparent: Boolean; var oDest: TKSBytes; out oDestLen: Integer);
procedure KSGzipEncode(const iSrc: TKSBytes; iSrcLen: Integer; iLevel: Integer; var oDest: TKSBytes; out oDestLen: Integer);





implementation

const
	MAXBITS = 15;
	MAXLCODES = 286;
	MAXDCODES = 30;
	FIXLCODES = 288;
	WINDOW_SIZE = 32768;
	WINDOW_MASK = 32767;
	MAX_MATCH = 258;
	MIN_MATCH = 3;
	HASH_SIZE = 32768;
	HASH_MASK = 32767;
	BLOCK_TOKENS = 32768;
	MAX_STORED = 65535;
	TOO_FAR = 4096;		// a match of length 3 that far back costs more than three literals

	// length codes 257..285
	LenBase: array[0..28] of Word = (
		3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31,
		35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258);
	LenExtra: array[0..28] of Byte = (
		0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2,
		3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0);

	// distance codes 0..29
	DistBase: array[0..29] of Word = (
		1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193,
		257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145,
		8193, 12289, 16385, 24577);
	DistExtra: array[0..29] of Byte = (
		0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6,
		7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13);

	// order in which the code length code lengths are stored
	ClOrder: array[0..18] of Byte = (16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15);

	// chain length limit per compression level 1..9
	MaxChainOfLevel: array[1..9] of Integer = (4, 8, 16, 32, 64, 128, 256, 1024, 4096);

type
	THuffTable = record
		Count: array[0..MAXBITS] of Word;		// number of symbols of each length
		Symbol: array[0..FIXLCODES - 1] of Word;		// symbols ordered by code
	end;

	TLenArray = array[0..FIXLCODES + MAXDCODES - 1] of Integer;
	TFreqArray = array[0..FIXLCODES - 1] of Integer;
	TByteLens = array[0..FIXLCODES - 1] of Byte;
	PByteLens = ^TByteLens;
	TCodeArray = array[0..FIXLCODES - 1] of Word;





var
	gCrcTable: array[0..255] of Cardinal;
	gLenCode: array[0..MAX_MATCH] of Byte;		// match length -> length code 0..28
	gTablesReady: Boolean = False;
	gFixedLit: THuffTable;
	gFixedDist: THuffTable;





// Builds the decoding table from code lengths. Result: 0 = complete code, > 0 = incomplete code
// (that many codes left), < 0 = over-subscribed.
function BuildTable(var oTable: THuffTable; const iLens: TLenArray; iOfs, iNum: Integer): Integer;
var
	len, sym, left: Integer;
	offs: array[0..MAXBITS] of Integer;
begin
	for len := 0 to MAXBITS do oTable.Count[len] := 0;
	for sym := 0 to iNum - 1 do Inc(oTable.Count[iLens[iOfs + sym]]);
	if (oTable.Count[0] = iNum) then
	begin
		Result := 0;		// no codes at all
		Exit;
	end;

	left := 1;
	for len := 1 to MAXBITS do
	begin
		left := left shl 1;
		left := left - oTable.Count[len];
		if (left < 0) then
		begin
			Result := left;
			Exit;
		end;
	end;

	offs[1] := 0;
	for len := 1 to MAXBITS - 1 do offs[len + 1] := offs[len] + oTable.Count[len];
	for sym := 0 to iNum - 1 do
	begin
		if (iLens[iOfs + sym] <> 0) then
		begin
			oTable.Symbol[offs[iLens[iOfs + sym]]] := sym;
			Inc(offs[iLens[iOfs + sym]]);
		end;
	end;
	Result := left;
end;





procedure InitTables();
var
	i, k: Integer;
	lens: TLenArray;
begin
	if (gTablesReady) then Exit;

	for i := 0 to 255 do
	begin
		gCrcTable[i] := Cardinal(i);
		for k := 0 to 7 do
		begin
			if ((gCrcTable[i] and 1) <> 0) then
				gCrcTable[i] := (gCrcTable[i] shr 1) xor $EDB88320
			else
				gCrcTable[i] := gCrcTable[i] shr 1;
		end;
	end;

	// match length -> length code. Code 28 (258) must win over code 27 (227..258 would also fit)
	for i := 0 to 27 do
	begin
		for k := LenBase[i] to LenBase[i] + (1 shl LenExtra[i]) - 1 do
		begin
			if (k <= MAX_MATCH) then gLenCode[k] := i;
		end;
	end;
	gLenCode[MAX_MATCH] := 28;

	// the fixed Huffman codes of RFC 1951 3.2.6
	for i := 0 to 143 do lens[i] := 8;
	for i := 144 to 255 do lens[i] := 9;
	for i := 256 to 279 do lens[i] := 7;
	for i := 280 to 287 do lens[i] := 8;
	BuildTable(gFixedLit, lens, 0, FIXLCODES);
	for i := 0 to MAXDCODES - 1 do lens[i] := 5;
	BuildTable(gFixedDist, lens, 0, MAXDCODES);

	gTablesReady := True;
end;





function KSCrc32(iCrc: Cardinal; const iBuf: TKSBytes; iStart, iLen: Integer): Cardinal;
var
	i: Integer;
	c: Cardinal;
begin
	InitTables();
	c := iCrc xor $FFFFFFFF;
	for i := iStart to iStart + iLen - 1 do
	begin
		c := gCrcTable[(c xor iBuf[i]) and $FF] xor (c shr 8);
	end;
	Result := c xor $FFFFFFFF;
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// Inflate

type
	TInflater = class
	private
		fSrc: TKSBytes;
		fSrcEnd: Integer;
		fInPos: Integer;
		fBitBuf: Cardinal;
		fBitCnt: Integer;
		fOut: TKSBytes;
		fOutLen: Integer;
		procedure Fail(const iMsg: string);
		function Bits(iNeed: Integer): Integer;
		procedure Reserve(iMore: Integer);
		function Decode(const iTable: THuffTable): Integer;
		procedure StoredBlock();
		procedure Codes(const iLit, iDist: THuffTable);
		procedure DynBlock();
	public
		constructor Create(const iSrc: TKSBytes; iStart, iEnd, iSizeHint: Integer);
		procedure Run();
		property Output: TKSBytes read fOut;
		property OutLen: Integer read fOutLen;
		property InPos: Integer read fInPos;
	end;





constructor TInflater.Create(const iSrc: TKSBytes; iStart, iEnd, iSizeHint: Integer);
begin
	inherited Create();
	fSrc := iSrc;
	fInPos := iStart;
	fSrcEnd := iEnd;
	fBitBuf := 0;
	fBitCnt := 0;
	fOutLen := 0;
	if (iSizeHint <= 0) then iSizeHint := (iEnd - iStart) * 4;
	if (iSizeHint < 256) then iSizeHint := 256;
	SetLength(fOut, iSizeHint);
end;





procedure TInflater.Fail(const iMsg: string);
begin
	raise EKSFlate.Create('inflate: ' + iMsg);
end;





function TInflater.Bits(iNeed: Integer): Integer;
var
	val: Cardinal;
begin
	val := fBitBuf;
	while (fBitCnt < iNeed) do
	begin
		if (fInPos >= fSrcEnd) then Fail('unexpected end of data');
		val := val or (Cardinal(fSrc[fInPos]) shl fBitCnt);
		Inc(fInPos);
		fBitCnt := fBitCnt + 8;
	end;
	fBitBuf := val shr iNeed;
	fBitCnt := fBitCnt - iNeed;
	Result := Integer(val and ((Cardinal(1) shl iNeed) - 1));
end;





procedure TInflater.Reserve(iMore: Integer);
var
	newSize: Integer;
begin
	if (fOutLen + iMore <= Length(fOut)) then Exit;
	newSize := Length(fOut) * 2;
	if (newSize < fOutLen + iMore) then newSize := fOutLen + iMore;
	SetLength(fOut, newSize);
end;





function TInflater.Decode(const iTable: THuffTable): Integer;
var
	code, first, index, len, count: Integer;
begin
	code := 0;
	first := 0;
	index := 0;
	for len := 1 to MAXBITS do
	begin
		code := code or Bits(1);
		count := iTable.Count[len];
		if (code - count < first) then
		begin
			Result := iTable.Symbol[index + (code - first)];
			Exit;
		end;
		index := index + count;
		first := (first + count) shl 1;
		code := code shl 1;
	end;
	Fail('invalid Huffman code');
	Result := -1;
end;





procedure TInflater.StoredBlock();
var
	len, nlen, i: Integer;
begin
	fBitBuf := 0;		// drop the rest of the current byte
	fBitCnt := 0;
	if (fInPos + 4 > fSrcEnd) then Fail('unexpected end of data');
	len := Integer(fSrc[fInPos]) or (Integer(fSrc[fInPos + 1]) shl 8);
	nlen := Integer(fSrc[fInPos + 2]) or (Integer(fSrc[fInPos + 3]) shl 8);
	fInPos := fInPos + 4;
	if (len <> ((not nlen) and $FFFF)) then Fail('stored block length mismatch');
	if (fInPos + len > fSrcEnd) then Fail('unexpected end of data');
	Reserve(len);
	for i := 0 to len - 1 do
	begin
		fOut[fOutLen + i] := fSrc[fInPos + i];
	end;
	fOutLen := fOutLen + len;
	fInPos := fInPos + len;
end;





procedure TInflater.Codes(const iLit, iDist: THuffTable);
var
	sym, len, dist, i: Integer;
begin
	while (True) do
	begin
		sym := Decode(iLit);
		if (sym < 256) then
		begin
			Reserve(1);
			fOut[fOutLen] := Byte(sym);
			Inc(fOutLen);
		end
		else if (sym = 256) then
		begin
			Break;
		end
		else
		begin
			sym := sym - 257;
			if (sym >= 29) then Fail('invalid length code');
			len := LenBase[sym] + Bits(LenExtra[sym]);
			sym := Decode(iDist);
			if (sym >= 30) then Fail('invalid distance code');
			dist := DistBase[sym] + Bits(DistExtra[sym]);
			if (dist > fOutLen) then Fail('distance too far back');
			Reserve(len);
			for i := 0 to len - 1 do
			begin
				fOut[fOutLen] := fOut[fOutLen - dist];
				Inc(fOutLen);
			end;
		end;
	end;
end;





procedure TInflater.DynBlock();
var
	nlen, ndist, ncode, i, err, sym, len, rep: Integer;
	lens: TLenArray;
	lenTable, distTable: THuffTable;
begin
	nlen := Bits(5) + 257;
	ndist := Bits(5) + 1;
	ncode := Bits(4) + 4;
	if ((nlen > MAXLCODES) or (ndist > MAXDCODES)) then Fail('too many length or distance codes');

	for i := 0 to 18 do lens[i] := 0;
	for i := 0 to ncode - 1 do lens[ClOrder[i]] := Bits(3);
	err := BuildTable(lenTable, lens, 0, 19);
	if (err <> 0) then Fail('bad code length code');

	i := 0;
	while (i < nlen + ndist) do
	begin
		sym := Decode(lenTable);
		if (sym < 16) then
		begin
			lens[i] := sym;
			Inc(i);
		end
		else
		begin
			len := 0;
			if (sym = 16) then
			begin
				if (i = 0) then Fail('repeat with no previous length');
				len := lens[i - 1];
				rep := 3 + Bits(2);
			end
			else if (sym = 17) then
				rep := 3 + Bits(3)
			else
				rep := 11 + Bits(7);
			if (i + rep > nlen + ndist) then Fail('too many lengths');
			while (rep > 0) do
			begin
				lens[i] := len;
				Inc(i);
				Dec(rep);
			end;
		end;
	end;

	if (lens[256] = 0) then Fail('no end-of-block code');

	err := BuildTable(lenTable, lens, 0, nlen);
	if ((err <> 0) and ((err < 0) or (nlen <> lenTable.Count[0] + lenTable.Count[1]))) then Fail('bad literal/length code');
	err := BuildTable(distTable, lens, nlen, ndist);
	if ((err <> 0) and ((err < 0) or (ndist <> distTable.Count[0] + distTable.Count[1]))) then Fail('bad distance code');
	Codes(lenTable, distTable);
end;





procedure TInflater.Run();
var
	last, btype: Integer;
begin
	InitTables();
	repeat
		last := Bits(1);
		btype := Bits(2);
		case btype of
			0: StoredBlock();
			1: Codes(gFixedLit, gFixedDist);
			2: DynBlock();
		else
			Fail('invalid block type');
		end;
	until (last <> 0);
	// Bits() reads a byte at a time and only as many as needed, so no whole unused byte is left in
	// the bit buffer and fInPos is the first byte after the stream.
end;





procedure KSInflateRaw(const iSrc: TKSBytes; iStart, iEnd: Integer; iSizeHint: Integer; var oDest: TKSBytes; out oDestLen: Integer; out oUsed: Integer);
var
	inf: TInflater;
begin
	inf := TInflater.Create(iSrc, iStart, iEnd, iSizeHint);
	try
		inf.Run();
		oDest := inf.Output;
		oDestLen := inf.OutLen;
		oUsed := inf.InPos;
	finally
		inf.Free();
	end;
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// Huffman code construction for the deflater

// Code lengths from symbol frequencies (limited to iMaxBits). Always yields at least two codes, like zlib.
procedure MakeLengths(const iFreq: TFreqArray; iNum, iMaxBits: Integer; var oLens: TByteLens);
var
	f: TFreqArray;
	weight, parent, act: array[0..2 * FIXLCODES] of Integer;
	i, used, nNodes, nAct, a, b, ia, ib, depth, maxDepth, node: Integer;
begin
	for i := 0 to iNum - 1 do f[i] := iFreq[i];

	repeat
		used := 0;
		for i := 0 to iNum - 1 do
		begin
			if (f[i] > 0) then Inc(used);
		end;
		// two codes at least: a lone code would get length 0 and could not be written
		i := 0;
		while (used < 2) do
		begin
			if (f[i] = 0) then
			begin
				f[i] := 1;
				Inc(used);
			end;
			Inc(i);
		end;

		// Huffman tree by repeatedly joining the two lightest nodes (n is small, quadratic is fine)
		nAct := 0;
		for i := 0 to iNum - 1 do
		begin
			weight[i] := f[i];
			parent[i] := -1;
			if (f[i] > 0) then
			begin
				act[nAct] := i;
				Inc(nAct);
			end;
		end;
		nNodes := iNum;
		while (nAct > 1) do
		begin
			a := 0;
			b := 1;
			if (weight[act[b]] < weight[act[a]]) then
			begin
				a := 1;
				b := 0;
			end;
			for i := 2 to nAct - 1 do
			begin
				if (weight[act[i]] < weight[act[a]]) then
				begin
					b := a;
					a := i;
				end
				else if (weight[act[i]] < weight[act[b]]) then
				begin
					b := i;
				end;
			end;
			ia := act[a];
			ib := act[b];
			weight[nNodes] := weight[ia] + weight[ib];
			parent[nNodes] := -1;
			parent[ia] := nNodes;
			parent[ib] := nNodes;
			// replace the joined pair by the new node
			if (a > b) then
			begin
				act[a] := act[nAct - 1];
				Dec(nAct);
				act[b] := nNodes;
			end
			else
			begin
				act[b] := act[nAct - 1];
				Dec(nAct);
				act[a] := nNodes;
			end;
			Inc(nNodes);
		end;

		maxDepth := 0;
		for i := 0 to iNum - 1 do
		begin
			if (f[i] > 0) then
			begin
				depth := 0;
				node := i;
				while (parent[node] >= 0) do
				begin
					node := parent[node];
					Inc(depth);
				end;
				oLens[i] := depth;
				if (depth > maxDepth) then maxDepth := depth;
			end
			else
				oLens[i] := 0;
		end;

		if (maxDepth > iMaxBits) then
		begin
			// too deep: flatten the frequencies and try again (they converge to all ones)
			for i := 0 to iNum - 1 do
			begin
				if (f[i] > 0) then f[i] := (f[i] + 1) div 2;
			end;
		end;
	until (maxDepth <= iMaxBits);
end;





function ReverseBits(iCode, iLen: Integer): Integer;
var
	i: Integer;
begin
	Result := 0;
	for i := 1 to iLen do
	begin
		Result := (Result shl 1) or (iCode and 1);
		iCode := iCode shr 1;
	end;
end;





// Canonical codes (RFC 1951 3.2.2), already bit-reversed because deflate sends Huffman codes MSB first
// into an LSB first bit stream.
procedure MakeCodes(const iLens: TByteLens; iNum: Integer; var oCodes: TCodeArray);
var
	blCount: array[0..MAXBITS] of Integer;
	nextCode: array[0..MAXBITS + 1] of Integer;
	i, bits, code: Integer;
begin
	for i := 0 to MAXBITS do blCount[i] := 0;
	for i := 0 to iNum - 1 do Inc(blCount[iLens[i]]);
	blCount[0] := 0;
	code := 0;
	for bits := 1 to MAXBITS do
	begin
		code := (code + blCount[bits - 1]) shl 1;
		nextCode[bits] := code;
	end;
	for i := 0 to iNum - 1 do
	begin
		if (iLens[i] <> 0) then
		begin
			oCodes[i] := ReverseBits(nextCode[iLens[i]], iLens[i]);
			Inc(nextCode[iLens[i]]);
		end
		else
			oCodes[i] := 0;
	end;
end;





function DistCodeOf(iDist: Integer): Integer;
var
	n, b: Integer;
begin
	n := iDist - 1;
	if (n < 4) then
	begin
		Result := n;
		Exit;
	end;
	b := 0;		// index of the highest set bit of n
	while ((n shr (b + 1)) <> 0) do Inc(b);
	Result := 2 * b + ((n shr (b - 1)) and 1);
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// Deflate

type
	TDeflater = class
	private
		fSrc: TKSBytes;
		fN: Integer;
		fLevel: Integer;
		fMaxChain: Integer;
		fLazy: Boolean;
		fOut: TKSBytes;
		fOutLen: Integer;
		fBitBuf: Cardinal;
		fBitCnt: Integer;
		fHead: array of Integer;
		fPrev: array of Integer;
		fTokDist: array of Word;		// 0 = literal
		fTokVal: array of Word;		// literal byte or match length
		fTokCnt: Integer;
		fBlockStart: Integer;		// input offset of the first byte covered by the current tokens
		fCovered: Integer;		// number of input bytes covered by the current tokens
		procedure PutByte(iB: Integer);
		procedure PutBits(iVal, iCount: Integer);
		procedure AlignByte();
		function HashAt(iPos: Integer): Integer;
		procedure InsertHash(iPos: Integer);
		procedure FindMatch(iPos: Integer; var oLen, oDist: Integer);
		procedure AddToken(iDist, iVal, iCovered: Integer);
		procedure WriteStored(iFrom, iCount: Integer; iFinal: Boolean);
		procedure FlushBlock(iFinal: Boolean);
		procedure RunLZ();
	public
		constructor Create(const iSrc: TKSBytes; iLen, iLevel: Integer);
		procedure Run();
		property Output: TKSBytes read fOut;
		property OutLen: Integer read fOutLen;
	end;





constructor TDeflater.Create(const iSrc: TKSBytes; iLen, iLevel: Integer);
var
	i: Integer;
begin
	inherited Create();
	InitTables();
	fSrc := iSrc;
	fN := iLen;
	if (iLevel < 0) then iLevel := KS_FLATE_DEFAULT_LEVEL;
	if (iLevel > 9) then iLevel := 9;
	fLevel := iLevel;
	fOutLen := 0;
	fBitBuf := 0;
	fBitCnt := 0;
	SetLength(fOut, iLen div 2 + 64);
	if (fLevel > 0) then
	begin
		fMaxChain := MaxChainOfLevel[fLevel];
		fLazy := (fLevel >= 3);
		SetLength(fHead, HASH_SIZE);
		for i := 0 to HASH_SIZE - 1 do fHead[i] := -1;
		SetLength(fPrev, WINDOW_SIZE);
		for i := 0 to WINDOW_SIZE - 1 do fPrev[i] := -1;
		SetLength(fTokDist, BLOCK_TOKENS);
		SetLength(fTokVal, BLOCK_TOKENS);
	end;
	fTokCnt := 0;
	fBlockStart := 0;
	fCovered := 0;
end;





procedure TDeflater.PutByte(iB: Integer);
begin
	if (fOutLen >= Length(fOut)) then SetLength(fOut, Length(fOut) * 2 + 64);
	fOut[fOutLen] := Byte(iB and $FF);
	Inc(fOutLen);
end;





// iCount <= 16
procedure TDeflater.PutBits(iVal, iCount: Integer);
begin
	fBitBuf := fBitBuf or (Cardinal(iVal) shl fBitCnt);
	fBitCnt := fBitCnt + iCount;
	while (fBitCnt >= 8) do
	begin
		PutByte(Integer(fBitBuf and $FF));
		fBitBuf := fBitBuf shr 8;
		fBitCnt := fBitCnt - 8;
	end;
end;





procedure TDeflater.AlignByte();
begin
	if (fBitCnt > 0) then
	begin
		PutByte(Integer(fBitBuf and $FF));
		fBitBuf := 0;
		fBitCnt := 0;
	end;
end;





function TDeflater.HashAt(iPos: Integer): Integer;
begin
	Result := ((Integer(fSrc[iPos]) shl 10) xor (Integer(fSrc[iPos + 1]) shl 5) xor Integer(fSrc[iPos + 2])) and HASH_MASK;
end;





procedure TDeflater.InsertHash(iPos: Integer);
var
	h: Integer;
begin
	h := HashAt(iPos);
	fPrev[iPos and WINDOW_MASK] := fHead[h];
	fHead[h] := iPos;
end;





procedure TDeflater.FindMatch(iPos: Integer; var oLen, oDist: Integer);
var
	cand, chain, maxLen, best, bestDist, l: Integer;
begin
	best := 0;
	bestDist := 0;
	maxLen := fN - iPos;
	if (maxLen > MAX_MATCH) then maxLen := MAX_MATCH;
	cand := fHead[HashAt(iPos)];
	chain := fMaxChain;
	while ((cand >= 0) and (iPos - cand <= WINDOW_SIZE) and (chain > 0)) do
	begin
		if (fSrc[cand + best] = fSrc[iPos + best]) then
		begin
			l := 0;
			while ((l < maxLen) and (fSrc[cand + l] = fSrc[iPos + l])) do Inc(l);
			if (l > best) then
			begin
				best := l;
				bestDist := iPos - cand;
				if (l >= maxLen) then Break;
			end;
		end;
		cand := fPrev[cand and WINDOW_MASK];
		Dec(chain);
	end;
	if (best >= MIN_MATCH) then
	begin
		oLen := best;
		oDist := bestDist;
	end
	else
	begin
		oLen := 0;
		oDist := 0;
	end;
end;





procedure TDeflater.AddToken(iDist, iVal, iCovered: Integer);
begin
	fTokDist[fTokCnt] := Word(iDist);
	fTokVal[fTokCnt] := Word(iVal);
	Inc(fTokCnt);
	fCovered := fCovered + iCovered;
	if (fTokCnt >= BLOCK_TOKENS) then FlushBlock(False);
end;





procedure TDeflater.WriteStored(iFrom, iCount: Integer; iFinal: Boolean);
var
	chunk, i, fin: Integer;
begin
	// at least one block, also for no data at all
	repeat
		chunk := iCount;
		if (chunk > MAX_STORED) then chunk := MAX_STORED;
		fin := 0;
		if (iFinal and (chunk = iCount)) then fin := 1;
		PutBits(fin, 1);
		PutBits(0, 2);
		AlignByte();
		PutByte(chunk and $FF);
		PutByte((chunk shr 8) and $FF);
		PutByte((not chunk) and $FF);
		PutByte(((not chunk) shr 8) and $FF);
		for i := 0 to chunk - 1 do PutByte(fSrc[iFrom + i]);
		iFrom := iFrom + chunk;
		iCount := iCount - chunk;
	until (iCount <= 0);
end;





procedure TDeflater.FlushBlock(iFinal: Boolean);
var
	litFreq, distFreq, clFreq: TFreqArray;
	litLens, distLens, clLens, fixLens, fixDistLens: TByteLens;
	litCodes, distCodes, clCodes: TCodeArray;
	seq: array[0..MAXLCODES + MAXDCODES] of Byte;
	clSym, clExtra: array[0..MAXLCODES + MAXDCODES] of Byte;
	nSeq, nClSyms, nlit, ndist, ncl, i, j, sym, lc, dc, run, rep: Integer;
	costDyn, costFix, costStored, chunks, useType: Integer;		// useType: 0 stored, 1 fixed, 2 dynamic
	pLit, pDist: PByteLens;
begin
	for i := 0 to FIXLCODES - 1 do
	begin
		litFreq[i] := 0;
		distFreq[i] := 0;
		clFreq[i] := 0;
	end;
	litFreq[256] := 1;
	for i := 0 to fTokCnt - 1 do
	begin
		if (fTokDist[i] = 0) then
			Inc(litFreq[fTokVal[i]])
		else
		begin
			Inc(litFreq[257 + gLenCode[fTokVal[i]]]);
			Inc(distFreq[DistCodeOf(fTokDist[i])]);
		end;
	end;

	// --- dynamic tables
	MakeLengths(litFreq, MAXLCODES, MAXBITS, litLens);
	MakeLengths(distFreq, MAXDCODES, MAXBITS, distLens);
	nlit := MAXLCODES;
	while ((nlit > 257) and (litLens[nlit - 1] = 0)) do Dec(nlit);
	ndist := MAXDCODES;
	while ((ndist > 1) and (distLens[ndist - 1] = 0)) do Dec(ndist);
	nSeq := nlit + ndist;
	for i := 0 to nlit - 1 do seq[i] := litLens[i];
	for i := 0 to ndist - 1 do seq[nlit + i] := distLens[i];

	// run-length coding of the lengths with symbols 16, 17 and 18
	nClSyms := 0;
	i := 0;
	while (i < nSeq) do
	begin
		j := i;
		while ((j < nSeq) and (seq[j] = seq[i])) do Inc(j);
		run := j - i;
		if (seq[i] = 0) then
		begin
			while (run >= 11) do
			begin
				rep := run;
				if (rep > 138) then rep := 138;
				clSym[nClSyms] := 18;
				clExtra[nClSyms] := rep - 11;
				Inc(nClSyms);
				run := run - rep;
			end;
			if (run >= 3) then
			begin
				clSym[nClSyms] := 17;
				clExtra[nClSyms] := run - 3;
				Inc(nClSyms);
				run := 0;
			end;
			while (run > 0) do
			begin
				clSym[nClSyms] := 0;
				clExtra[nClSyms] := 0;
				Inc(nClSyms);
				Dec(run);
			end;
		end
		else
		begin
			clSym[nClSyms] := seq[i];
			clExtra[nClSyms] := 0;
			Inc(nClSyms);
			Dec(run);
			while (run >= 3) do
			begin
				rep := run;
				if (rep > 6) then rep := 6;
				clSym[nClSyms] := 16;
				clExtra[nClSyms] := rep - 3;
				Inc(nClSyms);
				run := run - rep;
			end;
			while (run > 0) do
			begin
				clSym[nClSyms] := seq[i];
				clExtra[nClSyms] := 0;
				Inc(nClSyms);
				Dec(run);
			end;
		end;
		i := j;
	end;
	for i := 0 to nClSyms - 1 do Inc(clFreq[clSym[i]]);
	MakeLengths(clFreq, 19, 7, clLens);
	ncl := 19;
	while ((ncl > 4) and (clLens[ClOrder[ncl - 1]] = 0)) do Dec(ncl);

	// --- costs in bits
	costDyn := 3 + 5 + 5 + 4 + 3 * ncl;
	for i := 0 to nClSyms - 1 do
	begin
		costDyn := costDyn + clLens[clSym[i]];
		if (clSym[i] = 16) then costDyn := costDyn + 2
		else if (clSym[i] = 17) then costDyn := costDyn + 3
		else if (clSym[i] = 18) then costDyn := costDyn + 7;
	end;
	for i := 0 to 143 do fixLens[i] := 8;
	for i := 144 to 255 do fixLens[i] := 9;
	for i := 256 to 279 do fixLens[i] := 7;
	for i := 280 to 287 do fixLens[i] := 8;
	for i := 0 to MAXDCODES - 1 do fixDistLens[i] := 5;
	costFix := 3;
	for i := 0 to MAXLCODES - 1 do
	begin
		if (litFreq[i] > 0) then
		begin
			costDyn := costDyn + litFreq[i] * litLens[i];
			costFix := costFix + litFreq[i] * fixLens[i];
			if (i >= 257) then
			begin
				costDyn := costDyn + litFreq[i] * LenExtra[i - 257];
				costFix := costFix + litFreq[i] * LenExtra[i - 257];
			end;
		end;
	end;
	for i := 0 to MAXDCODES - 1 do
	begin
		if (distFreq[i] > 0) then
		begin
			costDyn := costDyn + distFreq[i] * (distLens[i] + DistExtra[i]);
			costFix := costFix + distFreq[i] * (5 + DistExtra[i]);
		end;
	end;
	chunks := (fCovered + MAX_STORED - 1) div MAX_STORED;
	if (chunks < 1) then chunks := 1;
	costStored := chunks * (3 + 7 + 32) + 8 * fCovered;

	useType := 2;
	if (costFix <= costDyn) then useType := 1;
	if ((costStored < costDyn) and (costStored < costFix)) then useType := 0;

	if (useType = 0) then
	begin
		WriteStored(fBlockStart, fCovered, iFinal);
	end
	else
	begin
		if (iFinal) then PutBits(1, 1) else PutBits(0, 1);
		if (useType = 1) then
		begin
			PutBits(1, 2);
			MakeCodes(fixLens, FIXLCODES, litCodes);
			MakeCodes(fixDistLens, MAXDCODES, distCodes);
			pLit := @fixLens;
			pDist := @fixDistLens;
		end
		else
		begin
			PutBits(2, 2);
			PutBits(nlit - 257, 5);
			PutBits(ndist - 1, 5);
			PutBits(ncl - 4, 4);
			for i := 0 to ncl - 1 do PutBits(clLens[ClOrder[i]], 3);
			MakeCodes(clLens, 19, clCodes);
			for i := 0 to nClSyms - 1 do
			begin
				PutBits(clCodes[clSym[i]], clLens[clSym[i]]);
				if (clSym[i] = 16) then PutBits(clExtra[i], 2)
				else if (clSym[i] = 17) then PutBits(clExtra[i], 3)
				else if (clSym[i] = 18) then PutBits(clExtra[i], 7);
			end;
			MakeCodes(litLens, MAXLCODES, litCodes);
			MakeCodes(distLens, MAXDCODES, distCodes);
			pLit := @litLens;
			pDist := @distLens;
		end;

		for i := 0 to fTokCnt - 1 do
		begin
			if (fTokDist[i] = 0) then
			begin
				sym := fTokVal[i];
				PutBits(litCodes[sym], pLit^[sym]);
			end
			else
			begin
				lc := gLenCode[fTokVal[i]];
				sym := 257 + lc;
				PutBits(litCodes[sym], pLit^[sym]);
				if (LenExtra[lc] > 0) then PutBits(fTokVal[i] - LenBase[lc], LenExtra[lc]);
				dc := DistCodeOf(fTokDist[i]);
				PutBits(distCodes[dc], pDist^[dc]);
				if (DistExtra[dc] > 0) then PutBits(fTokDist[i] - DistBase[dc], DistExtra[dc]);
			end;
		end;
		PutBits(litCodes[256], pLit^[256]);
	end;

	fBlockStart := fBlockStart + fCovered;
	fCovered := 0;
	fTokCnt := 0;
end;





procedure TDeflater.RunLZ();
var
	pos, curLen, curDist, prevLen, prevDist, k: Integer;
	havePrev: Boolean;
begin
	pos := 0;
	havePrev := False;
	prevLen := 0;
	prevDist := 0;
	while (pos < fN) do
	begin
		curLen := 0;
		curDist := 0;
		if (pos + MIN_MATCH <= fN) then
		begin
			FindMatch(pos, curLen, curDist);
			InsertHash(pos);
			if ((curLen = MIN_MATCH) and (curDist > TOO_FAR)) then curLen := 0;
		end;

		if (havePrev) then
		begin
			if (curLen > prevLen) then
			begin
				// the match starting one byte later is longer: the byte before it stays a literal
				AddToken(0, fSrc[pos - 1], 1);
				prevLen := curLen;
				prevDist := curDist;
				Inc(pos);
			end
			else
			begin
				AddToken(prevDist, prevLen, prevLen);
				// hash the positions inside the match that were not inserted yet
				for k := pos + 1 to pos + prevLen - 2 do
				begin
					if (k + MIN_MATCH <= fN) then InsertHash(k);
				end;
				pos := pos - 1 + prevLen;
				havePrev := False;
			end;
		end
		else if (curLen >= MIN_MATCH) then
		begin
			if (fLazy) then
			begin
				prevLen := curLen;
				prevDist := curDist;
				havePrev := True;
				Inc(pos);
			end
			else
			begin
				AddToken(curDist, curLen, curLen);
				for k := pos + 1 to pos + curLen - 1 do
				begin
					if (k + MIN_MATCH <= fN) then InsertHash(k);
				end;
				pos := pos + curLen;
			end;
		end
		else
		begin
			AddToken(0, fSrc[pos], 1);
			Inc(pos);
		end;
	end;
	if (havePrev) then
	begin
		AddToken(prevDist, prevLen, prevLen);
	end;
	FlushBlock(True);
end;





procedure TDeflater.Run();
begin
	if (fLevel = 0) then
		WriteStored(0, fN, True)
	else
		RunLZ();
	AlignByte();
end;





procedure KSDeflateRaw(const iSrc: TKSBytes; iSrcLen: Integer; iLevel: Integer; var oDest: TKSBytes; out oDestLen: Integer);
var
	d: TDeflater;
begin
	d := TDeflater.Create(iSrc, iSrcLen, iLevel);
	try
		d.Run();
		oDest := d.Output;
		oDestLen := d.OutLen;
	finally
		d.Free();
	end;
end;





////////////////////////////////////////////////////////////////////////////////////////////////////
// gzip container

function KSIsGzip(const iSrc: TKSBytes; iSrcLen: Integer): Boolean;
begin
	Result := (iSrcLen >= 2) and (iSrc[0] = $1F) and (iSrc[1] = $8B);
end;





function ReadLE32(const iSrc: TKSBytes; iPos: Integer): Cardinal;
begin
	Result := Cardinal(iSrc[iPos]) or (Cardinal(iSrc[iPos + 1]) shl 8) or (Cardinal(iSrc[iPos + 2]) shl 16) or (Cardinal(iSrc[iPos + 3]) shl 24);
end;





procedure KSGzipDecode(const iSrc: TKSBytes; iSrcLen: Integer; iTransparent: Boolean; var oDest: TKSBytes; out oDestLen: Integer);
var
	pos, flg, xlen, hint, used, pieceLen, i: Integer;
	piece: TKSBytes;
	crc, tail: Cardinal;
	first: Boolean;
begin
	oDestLen := 0;
	if (not KSIsGzip(iSrc, iSrcLen)) then
	begin
		if (not iTransparent) then raise EKSFlate.Create('gzip: bad magic number');
		SetLength(oDest, iSrcLen);
		if (iSrcLen > 0) then Move(iSrc[0], oDest[0], iSrcLen);
		oDestLen := iSrcLen;
		Exit;
	end;

	SetLength(oDest, 0);
	first := True;
	pos := 0;
	while ((pos + 18 <= iSrcLen) and (iSrc[pos] = $1F) and (iSrc[pos + 1] = $8B)) do
	begin
		if (iSrc[pos + 2] <> 8) then raise EKSFlate.Create('gzip: unknown compression method');
		flg := iSrc[pos + 3];
		if ((flg and $E0) <> 0) then raise EKSFlate.Create('gzip: reserved flags set');
		pos := pos + 10;
		if ((flg and 4) <> 0) then		// FEXTRA
		begin
			if (pos + 2 > iSrcLen) then raise EKSFlate.Create('gzip: truncated header');
			xlen := Integer(iSrc[pos]) or (Integer(iSrc[pos + 1]) shl 8);
			pos := pos + 2 + xlen;
		end;
		if ((flg and 8) <> 0) then		// FNAME
		begin
			while ((pos < iSrcLen) and (iSrc[pos] <> 0)) do Inc(pos);
			Inc(pos);
		end;
		if ((flg and 16) <> 0) then		// FCOMMENT
		begin
			while ((pos < iSrcLen) and (iSrc[pos] <> 0)) do Inc(pos);
			Inc(pos);
		end;
		if ((flg and 2) <> 0) then pos := pos + 2;		// FHCRC
		if (pos >= iSrcLen) then raise EKSFlate.Create('gzip: truncated header');

		// for the first member the stored length of the last one is a good guess, use it to allocate once
		hint := 0;
		if (first) then
		begin
			tail := ReadLE32(iSrc, iSrcLen - 4);
			if ((Int64(tail) <= Int64(iSrcLen) * 1032 + 64) and (tail < $40000000)) then hint := Integer(tail);
		end;
		KSInflateRaw(iSrc, pos, iSrcLen, hint, piece, pieceLen, used);
		if (used + 8 > iSrcLen) then raise EKSFlate.Create('gzip: truncated trailer');
		crc := KSCrc32(0, piece, 0, pieceLen);
		if (crc <> ReadLE32(iSrc, used)) then raise EKSFlate.Create('gzip: CRC error');
		if (Cardinal(pieceLen) <> ReadLE32(iSrc, used + 4)) then raise EKSFlate.Create('gzip: length error');
		pos := used + 8;

		if (first) then
		begin
			oDest := piece;
			oDestLen := pieceLen;
			first := False;
		end
		else
		begin
			SetLength(oDest, oDestLen + pieceLen);
			for i := 0 to pieceLen - 1 do oDest[oDestLen + i] := piece[i];
			oDestLen := oDestLen + pieceLen;
		end;
		piece := nil;
	end;
	// whatever follows the last member (padding) is ignored, like gzip does with trailing zeros
end;





procedure KSGzipEncode(const iSrc: TKSBytes; iSrcLen: Integer; iLevel: Integer; var oDest: TKSBytes; out oDestLen: Integer);
var
	body: TKSBytes;
	bodyLen, i: Integer;
	crc: Cardinal;
begin
	KSDeflateRaw(iSrc, iSrcLen, iLevel, body, bodyLen);
	SetLength(oDest, bodyLen + 18);
	oDest[0] := $1F;
	oDest[1] := $8B;
	oDest[2] := 8;		// deflate
	for i := 3 to 8 do oDest[i] := 0;		// no flags, no time stamp, no extra flags
	oDest[9] := $0B;		// "NTFS" as the Windows zlib writes it
	for i := 0 to bodyLen - 1 do oDest[10 + i] := body[i];
	crc := KSCrc32(0, iSrc, 0, iSrcLen);
	for i := 0 to 3 do
	begin
		oDest[10 + bodyLen + i] := Byte((crc shr (8 * i)) and $FF);
		oDest[14 + bodyLen + i] := Byte((Cardinal(iSrcLen) shr (8 * i)) and $FF);
	end;
	oDestLen := bodyLen + 18;
end;





end.
