unit uKSAssetImport;

{$I ksdefs.inc}

{
  Asset import for level merging.

  A room of a Knytt Stories level does not contain pictures or music, only NUMBERS: TilesetA and
  TilesetB, Background (gradient), Music, AtmosA and AtmosB (ambiance). The number N means
    - the custom file inside the level folder, when there is one:
        Tilesets/Tileset<N>.png   Gradients/Gradient<N>.png   Music/Song<N>.ogg   Ambiance/Ambi<N>.ogg
    - otherwise the stock file of the Knytt Stories installation (<KS>/Data/...).
  So copying rooms from level A into level B is not enough: "tileset 5" of A is a different picture
  than "tileset 5" of B, unless the files happen to be identical.

  TKSAssetImporter works that out. For the rooms that are going to be copied it decides, per asset:
    keep   the number means the same thing in the target (same stock file, or identical custom file)
    reuse  the target already has an identical file under another number
    copy   the file is copied into the target level folder, under the same number when that is
           free there, otherwise under the lowest number that is free in BOTH levels (no room of either
           level uses it, no level folder has a file under it); the copied rooms get the new number
  Nothing on disk changes until Commit(); until then the plan is only in memory (Report). The assets
  whose number changes are listed in Changes, so that the user can confirm them before anything is copied.
  Order of use:   Plan(rooms)  ->  [ask the user, when ChangeCount > 0]  ->  RemapRoomData() for every
                  copied room  ->  Commit() when saving.

  Not handled (reported as a warning): custom object banks, and assets that are named only inside
  event parameters.
}

interface

uses
	Classes,
	SysUtils,
	uKSFiles,
	uKSRepresentations;





type
	TKSAssetKind = (akTileset, akGradient, akMusic, akAmbiance);
	TKSAssetFlags = array[TKSAssetKind, 0..255] of boolean;

	EKSAssetImport = class(Exception);

	TKSPendingCopy = record
		Kind: TKSAssetKind;
		SrcFile: string;
		DstFile: string;
		DstNumber: integer;
	end;

	TKSAssetImporter = class
	private
		fSource: TKSLevel;
		fTarget: TKSLevel;
		fKSDir: string;
		fReport: TStringList;
		fMap: array[TKSAssetKind, 0..255] of integer;		// source number -> target number, -1 = not referenced
		fSrcUsed: TKSAssetFlags;		// used by the rooms that are going to be copied
		fSrcAll: TKSAssetFlags;		// used by ANY room of the source level
		fTgtUsed: TKSAssetFlags;
		fReserved: TKSAssetFlags;
		fChanges: TStringList;		// assets that get another number in the copied rooms
		fPending: array of TKSPendingCopy;
		fPlanned: boolean;

		function  GetIsIdentity(): boolean;
		function  GetPendingCount(): integer;
		function  GetChangeCount(): integer;
		procedure MarkLevel(iLevel: TKSLevel; var oFlags: TKSAssetFlags);
		procedure CollectSource(iRooms: TList);
		procedure CollectTarget();
		procedure Resolve(iKind: TKSAssetKind; iNumber: integer);
		function  FindIdenticalInTarget(iKind: TKSAssetKind; const iFile: string): integer;
		function  AllocateNumber(iKind: TKSAssetKind): integer;
		procedure AddCopy(iKind: TKSAssetKind; const iSrcFile: string; iDstNumber: integer);
		procedure Note(const iMsg: string);
		procedure NoteChange(const iMsg: string);
	public
		constructor Create(iSource, iTarget: TKSLevel; const iKSDir: string = '');
		destructor Destroy(); override;

		{ iRooms: the TKSRoom objects (of the source level) that will be copied. Raises EKSAssetImport
		  when no free number is left. Does not touch any file. }
		procedure Plan(iRooms: TList);
		{ Rewrites the asset numbers of a COPIED room (call it on the new room's Data). }
		procedure RemapRoomData(var ioData: TKSRoomRec);
		{ Copies the planned files into the target level folder; returns how many files were written.
		  Never overwrites a different file (raises EKSAssetImport instead). }
		function  Commit(): integer;

		property Report: TStringList read fReport;
		{ One line per asset of the copied rooms that gets another number ("Tileset 5 -> 12: why"). Filled by
		  Plan(); when it is not empty, the user should be asked before the rooms are copied. }
		property Changes: TStringList read fChanges;
		property ChangeCount: integer read GetChangeCount;
		property IsIdentity: boolean read GetIsIdentity;		// nothing needs to change
		property PendingCount: integer read GetPendingCount;
		property Planned: boolean read fPlanned;
	end;





function  KSAssetKindName(iKind: TKSAssetKind): string;
{ path relative to a level folder, or to <KS>/Data for the stock assets }
function  KSAssetRelPath(iKind: TKSAssetKind; iNumber: integer): string;
function  KSLevelAssetFile(iLevel: TKSLevel; iKind: TKSAssetKind; iNumber: integer): string;
function  KSStockAssetFile(const iKSDir: string; iKind: TKSAssetKind; iNumber: integer): string;
function  KSFilesEqual(const iFileA, iFileB: string): boolean;





implementation

function KSAssetKindName(iKind: TKSAssetKind): string;
begin
	case iKind of
		akTileset:  Result := 'Tileset';
		akGradient: Result := 'Gradient';
		akMusic:    Result := 'Music';
		akAmbiance: Result := 'Ambiance';
	else
		Result := '?';
	end;
end;





function KSAssetRelPath(iKind: TKSAssetKind; iNumber: integer): string;
begin
	case iKind of
		akTileset:  Result := KSConcatPaths(['Tilesets', 'Tileset' + IntToStr(iNumber) + '.png']);
		akGradient: Result := KSConcatPaths(['Gradients', 'Gradient' + IntToStr(iNumber) + '.png']);
		akMusic:    Result := KSConcatPaths(['Music', 'Song' + IntToStr(iNumber) + '.ogg']);
		akAmbiance: Result := KSConcatPaths(['Ambiance', 'Ambi' + IntToStr(iNumber) + '.ogg']);
	else
		Result := '';
	end;
end;





function KSLevelAssetFile(iLevel: TKSLevel; iKind: TKSAssetKind; iNumber: integer): string;
begin
	Result := KSConcatPaths([iLevel.LevelDir, KSAssetRelPath(iKind, iNumber)]);
end;





function KSStockAssetFile(const iKSDir: string; iKind: TKSAssetKind; iNumber: integer): string;
begin
	Result := KSConcatPaths([iKSDir, 'Data', KSAssetRelPath(iKind, iNumber)]);
end;





function KSFilesEqual(const iFileA, iFileB: string): boolean;
const
	BUFSIZE = 65536;
var
	a, b: TFileStream;
	bufA, bufB: array of byte;
	n: integer;
begin
	Result := false;
	if not(FileExists(iFileA) and FileExists(iFileB)) then Exit;
	a := TFileStream.Create(iFileA, fmOpenRead or fmShareDenyNone);
	try
		b := TFileStream.Create(iFileB, fmOpenRead or fmShareDenyNone);
		try
			if (a.Size <> b.Size) then Exit;
			SetLength(bufA, BUFSIZE);
			SetLength(bufB, BUFSIZE);
			while (a.Position < a.Size) do
			begin
				n := a.Read(bufA[0], BUFSIZE);
				if (n <= 0) then Exit;
				if (b.Read(bufB[0], n) <> n) then Exit;
				if not(CompareMem(@bufA[0], @bufB[0], n)) then Exit;
			end;
			Result := true;
		finally
			b.Free();
		end;
	finally
		a.Free();
	end;
end;





///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// TKSAssetImporter:

constructor TKSAssetImporter.Create(iSource, iTarget: TKSLevel; const iKSDir: string);
var
	k: TKSAssetKind;
	i: integer;
begin
	inherited Create();
	fSource := iSource;
	fTarget := iTarget;
	if (iKSDir = '') then
	begin
		fKSDir := gKSDir;
	end
	else
	begin
		fKSDir := iKSDir;
	end;
	fReport := TStringList.Create();
	fChanges := TStringList.Create();
	for k := Low(TKSAssetKind) to High(TKSAssetKind) do
	begin
		for i := 0 to 255 do
		begin
			fMap[k, i] := -1;
			fSrcUsed[k, i] := false;
			fSrcAll[k, i] := false;
			fTgtUsed[k, i] := false;
			fReserved[k, i] := false;
		end;
	end;
end;





destructor TKSAssetImporter.Destroy();
begin
	fChanges.Free();
	fReport.Free();
	inherited Destroy();
end;





function TKSAssetImporter.GetIsIdentity(): boolean;
var
	k: TKSAssetKind;
	i: integer;
begin
	Result := true;
	for k := Low(TKSAssetKind) to High(TKSAssetKind) do
	begin
		for i := 0 to 255 do
		begin
			if ((fMap[k, i] >= 0) and (fMap[k, i] <> i)) then
			begin
				Result := false;
				Exit;
			end;
		end;
	end;
end;





function TKSAssetImporter.GetPendingCount(): integer;
begin
	Result := Length(fPending);
end;





function TKSAssetImporter.GetChangeCount(): integer;
begin
	Result := fChanges.Count;
end;





procedure TKSAssetImporter.Note(const iMsg: string);
begin
	fReport.Add(iMsg);
end;





procedure TKSAssetImporter.NoteChange(const iMsg: string);
begin
	fReport.Add(iMsg);
	fChanges.Add(iMsg);
end;





procedure TKSAssetImporter.CollectSource(iRooms: TList);
var
	i, l, y, x: integer;
	r: TKSRoom;
	bankSeen: array[0..255] of boolean;
begin
	for i := 0 to 255 do bankSeen[i] := false;
	for i := 0 to iRooms.Count - 1 do
	begin
		r := TKSRoom(iRooms[i]);
		// every referenced number is imported, also when no tile uses that tileset: KSLC loads all of them
		fSrcUsed[akTileset, r.Data.TilesetA] := true;
		fSrcUsed[akTileset, r.Data.TilesetB] := true;
		fSrcUsed[akGradient, r.Data.Background] := true;
		if (r.Data.Music <> 0) then fSrcUsed[akMusic, r.Data.Music] := true;
		if (r.Data.AtmosA <> 0) then fSrcUsed[akAmbiance, r.Data.AtmosA] := true;
		if (r.Data.AtmosB <> 0) then fSrcUsed[akAmbiance, r.Data.AtmosB] := true;

		// object banks without a stock folder are probably custom objects, which are not imported:
		for l := 4 to 7 do
		begin
			for y := 0 to 9 do
			begin
				for x := 0 to 24 do
				begin
					if ((r.Data.Obj[l].Obj[y, x] <> 0) and not(bankSeen[r.Data.Obj[l].Bank[y, x]])) then
					begin
						bankSeen[r.Data.Obj[l].Bank[y, x]] := true;
						if not(DirectoryExists(KSConcatPaths([fKSDir, 'Data', 'Objects', 'Bank' + IntToStr(r.Data.Obj[l].Bank[y, x])]))) then
						begin
							Note('WARNING: objects of bank ' + IntToStr(r.Data.Obj[l].Bank[y, x]) +
								' are used, but this bank is not in the Knytt Stories data folder; custom objects are not imported.');
						end;
					end;
				end;
			end;
		end;
	end;
end;





procedure TKSAssetImporter.MarkLevel(iLevel: TKSLevel; var oFlags: TKSAssetFlags);
var
	i: integer;
	r: TKSRoom;
begin
	for i := 0 to iLevel.NumRooms - 1 do
	begin
		r := iLevel.Room[i];
		oFlags[akTileset, r.Data.TilesetA] := true;
		oFlags[akTileset, r.Data.TilesetB] := true;
		oFlags[akGradient, r.Data.Background] := true;
		if (r.Data.Music <> 0) then oFlags[akMusic, r.Data.Music] := true;
		if (r.Data.AtmosA <> 0) then oFlags[akAmbiance, r.Data.AtmosA] := true;
		if (r.Data.AtmosB <> 0) then oFlags[akAmbiance, r.Data.AtmosB] := true;
	end;
end;





procedure TKSAssetImporter.CollectTarget();
begin
	// numbers the target's own rooms rely on; these must keep their meaning
	MarkLevel(fTarget, fTgtUsed);
	// numbers the source level uses anywhere: a new number avoids them too, so that rooms merged later
	// from the same source keep meaning what they meant
	MarkLevel(fSource, fSrcAll);
end;





function TKSAssetImporter.FindIdenticalInTarget(iKind: TKSAssetKind; const iFile: string): integer;
var
	m: integer;
	f: string;
begin
	for m := 0 to 255 do
	begin
		f := KSLevelAssetFile(fTarget, iKind, m);
		if (FileExists(f) and KSFilesEqual(iFile, f)) then
		begin
			Result := m;
			Exit;
		end;
	end;
	Result := -1;
end;





function TKSAssetImporter.AllocateNumber(iKind: TKSAssetKind): integer;
var
	pass, m: integer;
	strict, allowStock: boolean;
begin
	// 0 is never a custom number (for music and ambiance it means "none").
	// Passes 0 and 1: a number that is free in BOTH levels (no room of the source or the target uses it, no
	// level folder has a file under it). Passes 2 and 3 only when there is none: free in the target, and not
	// used by the rooms that are copied. In each pair the first choice is a number that is not a stock asset
	// either, the second one shadows an unused stock asset.
	for pass := 0 to 3 do
	begin
		strict := (pass < 2);
		allowStock := Odd(pass);
		for m := 1 to 255 do
		begin
			if (fSrcUsed[iKind, m] or fTgtUsed[iKind, m] or fReserved[iKind, m]) then continue;
			if FileExists(KSLevelAssetFile(fTarget, iKind, m)) then continue;
			if (strict and (fSrcAll[iKind, m] or FileExists(KSLevelAssetFile(fSource, iKind, m)))) then continue;
			if (not(allowStock) and FileExists(KSStockAssetFile(fKSDir, iKind, m))) then continue;
			Result := m;
			Exit;
		end;
	end;
	raise EKSAssetImport.Create('No free ' + LowerCase(KSAssetKindName(iKind)) + ' number is left in the target level.');
end;





procedure TKSAssetImporter.AddCopy(iKind: TKSAssetKind; const iSrcFile: string; iDstNumber: integer);
var
	n: integer;
begin
	n := Length(fPending);
	SetLength(fPending, n + 1);
	fPending[n].Kind := iKind;
	fPending[n].SrcFile := iSrcFile;
	fPending[n].DstFile := KSLevelAssetFile(fTarget, iKind, iDstNumber);
	fPending[n].DstNumber := iDstNumber;
	fReserved[iKind, iDstNumber] := true;
end;





procedure TKSAssetImporter.Resolve(iKind: TKSAssetKind; iNumber: integer);
var
	name, srcFile, tgtFile: string;
	srcIsCustom, conflict, tgtHasOwn: boolean;
	m: integer;
begin
	name := KSAssetKindName(iKind) + ' ' + IntToStr(iNumber);

	srcFile := KSLevelAssetFile(fSource, iKind, iNumber);
	srcIsCustom := FileExists(srcFile);
	if not(srcIsCustom) then
	begin
		srcFile := KSStockAssetFile(fKSDir, iKind, iNumber);
		if not(FileExists(srcFile)) then
		begin
			fMap[iKind, iNumber] := iNumber;
			Note('WARNING: ' + name + ': no file in the source level and none in the Knytt Stories data; number kept.');
			Exit;
		end;
	end;

	tgtFile := KSLevelAssetFile(fTarget, iKind, iNumber);
	tgtHasOwn := FileExists(tgtFile);

	if (tgtHasOwn) then
	begin
		// the target has its own custom file under this number
		if KSFilesEqual(srcFile, tgtFile) then
		begin
			fMap[iKind, iNumber] := iNumber;
			Note(name + ': identical in the target, kept.');
			Exit;
		end;
	end
	else if not(srcIsCustom) then
	begin
		// stock asset in the source, and the target does not override it: same meaning there
		fMap[iKind, iNumber] := iNumber;
		Note(name + ': stock asset, kept.');
		Exit;
	end;

	// The file has to get a home in the target. An identical file under another number is the best one:
	m := FindIdenticalInTarget(iKind, srcFile);
	if (m >= 0) then
	begin
		fMap[iKind, iNumber] := m;
		NoteChange(name + ' -> ' + IntToStr(m) + ': the target already has an identical file as ' + IntToStr(m) + ', reused.');
		Exit;
	end;

	// Same number, when that is free. In the target the number may already mean something: its own custom
	// file, or the stock asset for the target's rooms that use it.
	conflict := tgtHasOwn or fTgtUsed[iKind, iNumber] or fReserved[iKind, iNumber] or not(srcIsCustom);
	if not(conflict) then
	begin
		fMap[iKind, iNumber] := iNumber;
		AddCopy(iKind, srcFile, iNumber);
		Note(name + ': custom file copied to the target.');
		Exit;
	end;

	m := AllocateNumber(iKind);
	fMap[iKind, iNumber] := m;
	AddCopy(iKind, srcFile, m);
	if not(srcIsCustom) then
	begin
		NoteChange(name + ' -> ' + IntToStr(m) + ': stock asset, but the target overrides ' + IntToStr(iNumber) +
			' with its own file; the stock file is copied as ' + IntToStr(m) + '.');
	end
	else if (tgtHasOwn) then
	begin
		NoteChange(name + ' -> ' + IntToStr(m) + ': the target has a different file under ' + IntToStr(iNumber) +
			'; the source file is copied as ' + IntToStr(m) + '.');
	end
	else if (fTgtUsed[iKind, iNumber]) then
	begin
		NoteChange(name + ' -> ' + IntToStr(m) + ': rooms of the target use the stock ' + LowerCase(KSAssetKindName(iKind)) +
			' ' + IntToStr(iNumber) + '; the source file is copied as ' + IntToStr(m) + '.');
	end
	else
	begin
		NoteChange(name + ' -> ' + IntToStr(m) + ': ' + IntToStr(iNumber) + ' is taken by another file copied in this merge; ' +
			'the source file is copied as ' + IntToStr(m) + '.');
	end;
end;





procedure TKSAssetImporter.Plan(iRooms: TList);
var
	k: TKSAssetKind;
	i: integer;
begin
	fReport.Clear();
	fChanges.Clear();
	SetLength(fPending, 0);
	for k := Low(TKSAssetKind) to High(TKSAssetKind) do
	begin
		for i := 0 to 255 do
		begin
			fMap[k, i] := -1;
			fSrcUsed[k, i] := false;
			fSrcAll[k, i] := false;
			fTgtUsed[k, i] := false;
			fReserved[k, i] := false;
		end;
	end;

	fPlanned := true;
	if (fSource = fTarget) then
	begin
		Note('Source and target are the same level, nothing to import.');
		Exit;
	end;

	CollectSource(iRooms);
	CollectTarget();
	for k := Low(TKSAssetKind) to High(TKSAssetKind) do
	begin
		for i := 0 to 255 do
		begin
			if (fSrcUsed[k, i]) then
			begin
				Resolve(k, i);
			end;
		end;
	end;
end;





procedure TKSAssetImporter.RemapRoomData(var ioData: TKSRoomRec);
	function Mapped(iKind: TKSAssetKind; iNumber: byte): byte;
	begin
		if (fMap[iKind, iNumber] >= 0) then
		begin
			Result := fMap[iKind, iNumber];
		end
		else
		begin
			Result := iNumber;
		end;
	end;
begin
	if (fSource = fTarget) then Exit;
	ioData.TilesetA := Mapped(akTileset, ioData.TilesetA);
	ioData.TilesetB := Mapped(akTileset, ioData.TilesetB);
	ioData.Background := Mapped(akGradient, ioData.Background);
	if (ioData.Music <> 0) then ioData.Music := Mapped(akMusic, ioData.Music);
	if (ioData.AtmosA <> 0) then ioData.AtmosA := Mapped(akAmbiance, ioData.AtmosA);
	if (ioData.AtmosB <> 0) then ioData.AtmosB := Mapped(akAmbiance, ioData.AtmosB);
end;





function TKSAssetImporter.Commit(): integer;
var
	i: integer;
	src, dst: TFileStream;
begin
	Result := 0;
	// first check everything, so that a problem does not leave half of the files copied
	for i := 0 to High(fPending) do
	begin
		if not(FileExists(fPending[i].SrcFile)) then
		begin
			raise EKSAssetImport.Create('Source file vanished: ' + fPending[i].SrcFile);
		end;
		if (FileExists(fPending[i].DstFile) and not(KSFilesEqual(fPending[i].SrcFile, fPending[i].DstFile))) then
		begin
			raise EKSAssetImport.Create('Refusing to overwrite a different file: ' + fPending[i].DstFile);
		end;
	end;

	for i := 0 to High(fPending) do
	begin
		if FileExists(fPending[i].DstFile) then continue;		// identical, already there
		ForceDirectories(ExtractFilePath(fPending[i].DstFile));
		src := TFileStream.Create(fPending[i].SrcFile, fmOpenRead or fmShareDenyNone);
		try
			dst := TFileStream.Create(fPending[i].DstFile, fmCreate);
			try
				dst.CopyFrom(src, 0);
			finally
				dst.Free();
			end;
		finally
			src.Free();
		end;
		Inc(Result);
	end;
	SetLength(fPending, 0);
end;





end.
