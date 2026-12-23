
unit uKSRoomView;

{$I ksdefs.inc}

interface

uses
	Classes,
	Types,
	SysUtils,
	Controls,
	Forms,
	Graphics,
	ExtCtrls,
	Messages,
	uKSPixMap,
	uKSImageIO,
	uKSGraphic,
	uVectors,
	uKSRepresentations;





type

	TKSRoomView = class(TGraphicControl)
	protected
		fLevel: TKSLevel;
		fRoom: TKSRoom;
		fXPos, fYPos: integer;		// when fRoom is nil, these coords are displayed in the window
		fRoomBackup: TKSRoomRec;		// contains the last-drawn data present in fLayImg, useful to decide whether to invalidate fLayImg[]
		fShowNeighbors: boolean;
		fLayWid: integer;
		fLayHei: integer;
		fBkgImg: TKSPixMap;		// gradient (opaque)
		fLayImg: array[0..8] of TKSPixMap;		// 0..3 tiles, 4..7 objects, 8 passability overlay
		fRoomImg: TKSPixMap;		// the composed, opaque picture
		fScreenBmp: TBitmap;		// fRoomImg as a native bitmap, rebuilt only when fScreenDirty
		fBuffer: TBitmap;		// double buffer for the overlays (vectors, crossed-out rooms)
		fScreenDirty: boolean;
		fObjectBlend: boolean;
		fLayVis: array[0..8] of boolean;
		fBkgVis: boolean;
		fBkgColor: integer;

		fShouldRedrawLay: boolean;		// upon Paint(), fLayImg & fRoomImg must be updated first
		fShouldCheckLay: boolean;		// upon Paint(), check whether fRoomBackup contains same data (update fLayImg & fRoomImg if not)
		fShouldRecompose: boolean;		// upon Paint(), fRoomImg must be recomposed

		fNumVectors: integer;
		fVector: array of TVGObject;

		fOnMouseLeave: TNotifyEvent;
		fOnMouseEnter: TNotifyEvent;

		procedure fSetRoom(iRoom: TKSRoom);
		procedure fSetShowNeighbors(iVal: boolean);
		function  fGetLayVis(iIdx: integer): boolean;
		procedure fSetLayVis(iIdx: integer; iVal: boolean);
		procedure fSetBkgVis(iVal: boolean);
		procedure fSetObjectBlend(iVal: boolean);

		procedure UpdateSize();		// updates fLayWid, fLayHei, Width and Height according to fShowNeighbors; sets fXXXImg array lengths

		procedure Paint(); override;

		procedure OnLevelChanged(Sender: TObject);		// only schedule an update, post a message
		procedure OnLevelDestroying(Sender: TObject);	// the level is going away, along with its rooms: let go of both

		procedure CheckRoomContents();		// checks fRoomBackup against fRoom.Data, updates fLayImg and fRoomImg if necessary
		procedure RedrawImgs();		// updates fBkgImg, fLayImg and fRoomImg
		procedure EnsureTileset(iTileset: TKSTileset);
		procedure RedrawBkgImg();
		procedure RedrawLayImgTile (iLayer: integer);		// updates fLayImg for tile layers
		procedure RedrawLayImgObj  (iLayer: integer);		// updates fLayImg for obj layers
		procedure RedrawLayImgPass ();		// updates fLayImg[8] for passability
		procedure RedrawBkgImgR    (t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom);
		procedure RedrawLayImgTileR(t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom; iLayer: integer);
		procedure RedrawLayImgObjR (t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom; iLayer: integer);
		procedure RedrawLayImgPassR(t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom);
		procedure RecomposeRoomImg();		// recomposes fRoomImg from fBkgImg and fLayImg[], updates bmpRoom
		procedure CrossOutBox(iCanvas: TCanvas; t, l, b, r: integer);

		procedure OnVectorChanged(Sender: TObject);
		procedure OnVectorDestroying(Sender: TObject);

		procedure CMMouseEnter(var Message: TMessage); message CM_MOUSEENTER;
		procedure CMMouseLeave(var Message: TMessage); message CM_MOUSELEAVE;

	public

		constructor Create(AOwner: TComponent); override;
		destructor  Destroy(); override;

		procedure RegVector(iVector: TVGObject);
		procedure RegUniqueVector(iVector: TVGObject);
		procedure RemVector(iVector: TVGObject);

		procedure InvalidateTileset();
		
		function  CanvasToLogical(iCanvasPt: TPoint; var oTileCoords: TPoint; var oPixelCoords: TPoint; var oRoom: TKSRoom): boolean;		// returns true if iCanvasPt is inside fRoom
		function  LogicalToCanvas(iTileCoords, iPixelCoords: TPoint; var oCanvasPt: TPoint): boolean;		// returns true if oCanvasPt is inside fRoom

		procedure SetCoords(iXPos, iYPos: integer);

		property Room: TKSRoom read fRoom write fSetRoom;
		{ False (default, like the original KSLC): a later object of the same layer overwrites the pixels
		  of an earlier one, transparent ones included. True: objects are alpha-blended over each other. }
		property ObjectBlend: boolean read fObjectBlend write fSetObjectBlend;
		property LayerVisible[idx: integer]: boolean read fGetLayVis write fSetLayVis;

	published

		property ShowNeighbors: boolean read fShowNeighbors write fSetShowNeighbors;		// also sets size!
		property BackgroundVisible: boolean read fBkgVis write fSetBkgVis;

		property OnMouseEnter: TNotifyEvent read fOnMouseEnter write fOnMouseEnter;
		property OnMouseLeave: TNotifyEvent read fOnMouseLeave write fOnMouseLeave;

		property Align;
		property Anchors;
		property PopupMenu;
		
		property OnMouseDown;
		property OnMouseUp;
		property OnMouseMove;
	end;





procedure Register;


















implementation





///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// globals:

procedure Register;
begin
	RegisterComponents('KSLC', [TKSRoomView]);
end;





function	MixColor(iOrigColor, iNewColor: TColor; iNewOpacity: byte): TColor;
var
	ro, go, bo: integer;
	rn, gn, bn: integer;
begin
	ro := iOrigColor and $ff;
	go := (iOrigColor and $ff00) shr 8;
	bo := (iOrigColor and $ff0000) shr 16;
	rn := iNewColor and $ff;
	gn := (iNewColor and $ff00) shr 8;
	bn := (iNewColor and $ff0000) shr 16;
	Result := (
		((ro * (255 - iNewOpacity) + rn * iNewOpacity) div 256) or
		(((go * (255 - iNewOpacity) + gn * iNewOpacity) div 256) shl 8) or
		(((bo * (255 - iNewOpacity) + bn * iNewOpacity) div 256) shl 16)
	);
end;





///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// TKSRoomView:

constructor TKSRoomView.Create(AOwner: TComponent);
var
	i: integer;
begin
	inherited Create(AOwner);
	for i := 0 to 7 do
	begin
		fLayVis[i] := true;
	end;
	fLayVis[8] := false;
	fBkgColor := $7f7f7f;
	fBkgVis := true;
	UpdateSize();
end;






destructor  TKSRoomView.Destroy();
var
	i: integer;
begin
	if (Assigned(fLevel)) then
	begin
		fLevel.ChangedListeners.Del(OnLevelChanged);
		fLevel.DestroyListeners.Del(OnLevelDestroying);
	end;
	for i := 0 to 8 do
	begin
		fLayImg[i].Free();
		fLayImg[i] := nil;
	end;
	fBkgImg.Free();
	fRoomImg.Free();
	fScreenBmp.Free();
	fBuffer.Free();
	fLayWid := 0;
	fLayHei := 0;
	inherited Destroy();
end;





procedure TKSRoomView.RegVector(iVector: TVGObject);
begin
	SetLength(fVector, fNumVectors + 1);
	iVector.OnChanged.Add(OnVectorChanged);
	iVector.OnDestroying.Add(OnVectorDestroying);
	fVector[fNumVectors] := iVector;
	fNumVectors := fNumVectors + 1;
	Invalidate();
end;





procedure TKSRoomView.RegUniqueVector(iVector: TVGObject);
var
	i: integer;
begin
	for i := 0 to fNumVectors - 1 do
	begin
		if (fVector[i] = iVector) then
		begin
			Exit;
		end;
	end;

	SetLength(fVector, fNumVectors + 1);
	iVector.OnChanged.Add(OnVectorChanged);
	iVector.OnDestroying.Add(OnVectorDestroying);
	fVector[fNumVectors] := iVector;
	fNumVectors := fNumVectors + 1;
	Invalidate();
end;





procedure TKSRoomView.RemVector(iVector: TVGObject);
var
	i: integer;
begin
	for i := 0 to fNumVectors - 1 do
	begin
		if (fVector[i] = iVector) then
		begin
			fVector[i] := fVector[fNumVectors - 1];
			fNumVectors := fNumVectors - 1;
			Invalidate();
			Exit;
		end;
	end;
end;





procedure TKSRoomView.fSetRoom(iRoom: TKSRoom);
begin
	fRoom := iRoom;
	if (Assigned(fRoom) and (fRoom.Parent <> fLevel)) then
	begin
		if (Assigned(fLevel)) then
		begin
			fLevel.ChangedListeners.Del(OnLevelChanged);		// moving to another level: leave the old one
			fLevel.DestroyListeners.Del(OnLevelDestroying);
		end;
		fLevel := fRoom.Parent;
		if (Assigned(fLevel)) then
		begin
			fLevel.ChangedListeners.Add(OnLevelChanged);
			fLevel.DestroyListeners.Add(OnLevelDestroying);
		end;
	end;
	OnLevelChanged(Self);
end;





procedure TKSRoomView.fSetShowNeighbors(iVal: boolean);
begin
	if (iVal = fShowNeighbors) then
	begin
		Exit;
	end;

	fShowNeighbors := iVal;
	UpdateSize();
end;





function  TKSRoomView.fGetLayVis(iIdx: integer): boolean;
begin
	if ((iIdx < -1) or (iIdx > 8)) then
	begin
		Result := false;
		Exit;
	end;
	if (iIdx = -1) then
	begin
		Result := fBkgVis;
		Exit;
	end;
	
	Result := fLayVis[iIdx];
end;





procedure TKSRoomView.fSetLayVis(iIdx: integer; iVal: boolean);
begin
	if ((iIdx < -1) or (iIdx > 8)) then
	begin
		Exit;
	end;
	if (iIdx = -1) then
	begin
		fSetBkgVis(iVal);
		Exit;
	end;
	
	if (fLayVis[iIdx] = iVal) then
	begin
		Exit;
	end;
	fLayVis[iIdx] := iVal;
	if (iIdx = 8) then
	begin
		// the passability overlay is only computed while it is visible
		fShouldRedrawLay := true;
	end;
	fShouldRecompose := true;
	Invalidate();
end;





procedure TKSRoomView.fSetBkgVis(iVal: boolean);
begin
	if (fBkgVis = iVal) then
	begin
		Exit;
	end;
	fBkgVis := iVal;
	fShouldRecompose := true;
	Invalidate();
end;





procedure TKSRoomView.fSetObjectBlend(iVal: boolean);
begin
	if (fObjectBlend = iVal) then
	begin
		Exit;
	end;
	fObjectBlend := iVal;
	fShouldRedrawLay := true;
	Invalidate();
end;





procedure TKSRoomView.UpdateSize();
var
	i: integer;
begin
	if (fShowNeighbors) then
	begin
		fLayWid := 24 * 27 + 2;
		fLayHei := 24 * 12 + 2;
	end
	else
	begin
		fLayWid := 24 * 25;
		fLayHei := 24 * 10;
	end;

	// (re)allocate the pixel buffers; the old ones are reused, never leaked:
	for i := 0 to 8 do
	begin
		if not(Assigned(fLayImg[i])) then fLayImg[i] := TKSPixMap.Create();
		fLayImg[i].SetSize(fLayWid, fLayHei);
	end;
	if not(Assigned(fBkgImg)) then fBkgImg := TKSPixMap.Create();
	fBkgImg.SetSize(fLayWid, fLayHei);
	if not(Assigned(fRoomImg)) then fRoomImg := TKSPixMap.Create();
	fRoomImg.SetSize(fLayWid, fLayHei);
	fRoomImg.Fill(KSColorToPixel(fBkgColor));

	Self.Constraints.MaxHeight := fLayHei;
	Self.Constraints.MinHeight := fLayHei;
	Self.Constraints.MaxWidth := fLayWid;
	Self.Constraints.MinWidth := fLayWid;
	Self.Width := fLayWid;
	Self.Height := fLayHei;

	fScreenDirty := true;
	fShouldRedrawLay := true;
	Invalidate();
end;


//Added function to simplify Delpi->Lazarus compatibility
function Rect(aLeft,aTop,aRight,aBottom: LongInt): TRect;
begin
	result.Left := aLeft;		// not TRect.Create: Delphi 7 has no methods on TRect
	result.Top := aTop;
	result.Right := aRight;
	result.Bottom := aBottom;
end;

procedure TKSRoomView.Paint();
var
	i: integer;
begin
	if (fShouldRedrawLay) then
	begin
		RedrawImgs();
	end;
	if (fShouldCheckLay) then
	begin
		CheckRoomContents();
	end;
	if (fShouldRecompose) then
	begin
		RecomposeRoomImg();
	end;

	// fRoomImg -> native bitmap: one memory copy, and only when the picture actually changed
	if (fScreenDirty or not(Assigned(fScreenBmp))) then
	begin
		if not(Assigned(fScreenBmp)) then fScreenBmp := TBitmap.Create();
		KSPixMapToBitmap(fRoomImg, fScreenBmp);
		fScreenDirty := false;
	end;

	// double buffer (kept between paints) so that the overlay does not flicker:
	if not(Assigned(fBuffer)) then
	begin
		fBuffer := TBitmap.Create();
	end;
	if ((fBuffer.Width <> fLayWid) or (fBuffer.Height <> fLayHei)) then
	begin
		KSBitmapSetSize(fBuffer, fLayWid, fLayHei);
	end;

	fBuffer.Canvas.Draw(0, 0, fScreenBmp);

	if (fShowNeighbors) then
	begin
		// the four corners of the 27 x 12 frame never show a room:
		fBuffer.Canvas.Brush.Color := Self.Color;
		fBuffer.Canvas.Brush.Style := bsSolid;
		fBuffer.Canvas.FillRect(Rect(0, 0, 24, 24));
		fBuffer.Canvas.FillRect(Rect(626, 0, 650, 24));
		fBuffer.Canvas.FillRect(Rect(0, 266, 24, 290));
		fBuffer.Canvas.FillRect(Rect(626, 266, 650, 290));
	end;

	// draw missing rooms:
	fBuffer.Canvas.Pen.Color := 0;
	fBuffer.Canvas.Pen.Style := psSolid;
	if not(Assigned(fRoom)) then
	begin
		CrossOutBox(fBuffer.Canvas, 0, 0, fLayHei - 1, fLayWid - 1);
	end
	else if (fShowNeighbors) then
	begin
		if not(Assigned(fRoom.RoomUp))    then CrossOutBox(fBuffer.Canvas,   0,  24,  24, 625);
		if not(Assigned(fRoom.RoomLeft))  then CrossOutBox(fBuffer.Canvas,  24,   0, 265,  24);
		if not(Assigned(fRoom.RoomRight)) then CrossOutBox(fBuffer.Canvas,  24, 625, 265, 649);
		if not(Assigned(fRoom.RoomDown))  then CrossOutBox(fBuffer.Canvas, 265,  24, 289, 624);
	end;

	// draw vectors:
	for i := 0 to fNumVectors - 1 do
	begin
		if (
			fVector[i].Visible and
			((fVector[i].Room = fRoom) or not(Assigned(fVector[i].Room)))
		) then
		begin
			fVector[i].Draw(fBuffer.Canvas);
		end;
	end;

	Canvas.Draw(0, 0, fBuffer);
end;





procedure TKSRoomView.OnLevelChanged(Sender: TObject);
begin
	fShouldCheckLay := true;
	Invalidate();
end;





procedure TKSRoomView.OnLevelDestroying(Sender: TObject);
begin
	// the level frees itself together with its listener lists, so there is nothing to unregister from
	fLevel := nil;
	fRoom := nil;
	fShouldCheckLay := false;
	Invalidate();
end;





procedure TKSRoomView.CheckRoomContents();
begin
	// TODO: check layer by layer, update layers that don't match, recompose if needed
	RedrawImgs();		// until re-done, skip check and force an update every time

	fShouldCheckLay := false;
end;





procedure TKSRoomView.RedrawImgs();		// updates fBkgImg, fLayImg and fRoomImg
var
	i: integer;
begin
	if (not(Assigned(fRoom)) or not(Assigned(fLevel))) then
	begin
		fRoomImg.Fill(KSColorToPixel(fBkgColor));
		fScreenDirty := true;
		fShouldCheckLay := false;
		fShouldRedrawLay := false;
		fShouldRecompose := false;
		Exit;
	end;

	RedrawBkgImg();
	for i := 0 to 3 do
	begin
		RedrawLayImgTile(i);
	end;
	for i := 4 to 7 do
	begin
		RedrawLayImgObj(i);
	end;
	RedrawLayImgPass();
	RecomposeRoomImg();

	fRoomBackup := fRoom.Data;
	
	fShouldCheckLay := false;
	fShouldRedrawLay := false;
end;





procedure TKSRoomView.EnsureTileset(iTileset: TKSTileset);
begin
	if (not(Assigned(iTileset)) or Assigned(iTileset.Img)) then
	begin
		Exit;
	end;
	try
		fLevel.LoadTileset(iTileset.Number);
	except
		// TKSTileset.Load() has already logged it; a missing tileset just draws nothing
	end;
end;





procedure TKSRoomView.RedrawBkgImg();
begin
	fBkgImg.Clear();

	if (fShowNeighbors) then
	begin
		RedrawBkgImgR(25, 25, 265, 625, 25, 25, fRoom);
		if (Assigned(fRoom)) then
		begin
			RedrawBkgImgR( 25,   0, 265,  24, -576,   25, fRoom.RoomLeft);
			RedrawBkgImgR(  0,  25,  24, 625,   25, -216, fRoom.RoomUp);
			RedrawBkgImgR( 25, 626, 265, 649,  626,   25, fRoom.RoomRight);
			RedrawBkgImgR(266,  25, 290, 625,   25,  266, fRoom.RoomDown);
		end;
	end
	else
	begin
		RedrawBkgImgR(0, 0, 240, 600, 0, 0, fRoom);
	end;
end;





procedure TKSRoomView.RedrawBkgImgR(t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom);
var
	bkg: TKSImage;
begin
	if (not(Assigned(iRoom))) then
	begin
		Exit;
	end;

	bkg := fLevel.Background[iRoom.Data.Background];
	if (Assigned(bkg) and bkg.Empty) then
	begin
		try
			fLevel.LoadBackground(iRoom.Data.Background);
		except
			// already logged by TKSLevel.LoadBackground(); no gradient = nothing drawn
		end;
	end;
	
	if (Assigned(bkg) and not(bkg.Empty)) then
	begin
		// the gradient is repeated over the region; its (0,0) sits at (xpofs, ypofs):
		fBkgImg.TileFrom(bkg.Pix, l, t, r - l, b - t, xpofs, ypofs);
	end;
end;





procedure TKSRoomView.RedrawLayImgTile(iLayer: integer);		// updates fLayImg for tile layers
begin
	fLayImg[iLayer].Clear();

	if (fShowNeighbors) then
	begin
		RedrawLayImgTileR(25, 25, 265, 625, 25, 25, fRoom, iLayer);
		if Assigned(fRoom) then
		begin
			RedrawLayImgTileR( 25,   0, 265,  24, -576,   25, fRoom.RoomLeft,  iLayer);
			RedrawLayImgTileR(  0,  25,  24, 625,   25, -216, fRoom.RoomUp,    iLayer);
			RedrawLayImgTileR( 25, 626, 265, 649,  626,   25, fRoom.RoomRight, iLayer);
			RedrawLayImgTileR(266,  25, 290, 625,   25,  266, fRoom.RoomDown,  iLayer);
		end;
	end
	else
	begin
		RedrawLayImgTileR(0, 0, 240, 600, 0, 0, fRoom, iLayer);
	end;
end;





procedure TKSRoomView.RedrawLayImgTileR(t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom; iLayer: integer);
var
	RoomX, RoomY: integer;
	tv: integer;		// the tile byte: bit 7 selects the tileset, bits 0..6 the tile in it
	ts: TKSTileset;
begin
	if not(Assigned(iRoom)) then
	begin
		Exit;
	end;

	EnsureTileset(iRoom.Tileset[0]);
	EnsureTileset(iRoom.Tileset[1]);

	for RoomY := (t - ypofs) div 24 to (b - ypofs + 23) div 24 do
	begin
		if (RoomY < 0) or (RoomY >= 10) then
		begin
			continue;
		end;
		for RoomX := (l - xpofs) div 24 to (r - xpofs + 23) div 24 do
		begin
			if (RoomX < 0) or (RoomX >= 25) then
			begin
				continue;
			end;
			tv := iRoom.Data.Tile[iLayer].Tile[RoomY, RoomX];
			ts := iRoom.Tileset[tv shr 7];
			if not(Assigned(ts) and Assigned(ts.Img)) then
			begin
				continue;
			end;
			// whole 24 x 24 block, alpha included (the tile 0 of the sheet is transparent);
			// clipping to the layer is done by the pixmap
			fLayImg[iLayer].CopyFrom(ts.Img.Pix,
				((tv and $7f) mod 16) * 24, ((tv and $7f) div 16) * 24, 24, 24,
				RoomX * 24 + xpofs, RoomY * 24 + ypofs);
		end;		// for RoomX
	end;		// for RoomY
end;





procedure TKSRoomView.RedrawLayImgObj (iLayer: integer);		// updates fLayImg for obj layers
begin
	fLayImg[iLayer].Clear();

	// draw objects:
	if (fShowNeighbors) then
	begin
		RedrawLayImgObjR(25, 25, 265, 625, 25, 25, fRoom, iLayer);
		if Assigned(fRoom) then
		begin
			RedrawLayImgObjR( 25,   0, 265,  24, -576,   25, fRoom.RoomLeft,  iLayer);
			RedrawLayImgObjR(  0,  25,  24, 625,   25, -216, fRoom.RoomUp,    iLayer);
			RedrawLayImgObjR( 25, 626, 265, 649,  626,   25, fRoom.RoomRight, iLayer);
			RedrawLayImgObjR(266,  25, 290, 625,   25,  266, fRoom.RoomDown,  iLayer);
		end;
	end
	else
	begin
		RedrawLayImgObjR(0, 0, 240, 600, 0, 0, fRoom, iLayer);
	end;
end;





procedure TKSRoomView.RedrawLayImgObjR(t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom; iLayer: integer);
var
	Obj: TKSObject;
	RoomX, RoomY: integer;
begin
	if not(Assigned(iRoom)) then
	begin
		// already set to transparent in parent
		Exit;
	end;

	for RoomY := (t - ypofs) div 24 to (b - ypofs) div 24 do
	begin
		if ((RoomY < 0) or (RoomY >= 10)) then
		begin
			continue;
		end;
		for RoomX := (l - xpofs) div 24 to (r - xpofs) div 24 do
		begin
			if (RoomX < 0) or (RoomX >= 25) then
			begin
				continue;
			end;
			if (iRoom.Data.Obj[iLayer].Obj[RoomY, RoomX] = 0) then
			begin
				continue;
			end;
			obj := gKSObjects.GetObject(iRoom.Data.Obj[iLayer].Bank[RoomY, RoomX], iRoom.Data.Obj[iLayer].Obj[RoomY, RoomX]);
			if not(Assigned(obj)) then
			begin
				continue;
			end;
			obj.NeedImage();
			if not(Assigned(obj.Img) and not(obj.Img.Empty)) then
			begin
				continue;
			end;
			// the object is drawn at its own size (it can be bigger than a cell), top-left at the cell
			if (fObjectBlend) then
			begin
				fLayImg[iLayer].BlendFrom(obj.Img.Pix, 0, 0, obj.Img.Width, obj.Img.Height,
					RoomX * 24 + xpofs, RoomY * 24 + ypofs);
			end
			else
			begin
				// like the original KSLC: later objects of a layer overwrite earlier ones
				fLayImg[iLayer].CopyFrom(obj.Img.Pix, 0, 0, obj.Img.Width, obj.Img.Height,
					RoomX * 24 + xpofs, RoomY * 24 + ypofs);
			end;
		end;		// for RoomX
	end;		// for RoomY
end;





procedure TKSRoomView.RedrawLayImgPass();		// updates fLayImg[8] for passability
begin
	fLayImg[8].Clear();
	if not(fLayVis[8]) then
	begin
		Exit;		// nobody sees it, so do not pay for computing the passability of up to 5 rooms
	end;

	if (fShowNeighbors) then
	begin
		RedrawLayImgPassR(25, 25, 265, 625, 25, 25, fRoom);
		if Assigned(fRoom) then
		begin
			RedrawLayImgPassR( 25,   0, 265,  24, -576,   25, fRoom.RoomLeft);
			RedrawLayImgPassR(  0,  25,  24, 625,   25, -216, fRoom.RoomUp);
			RedrawLayImgPassR( 25, 626, 265, 649,  626,   25, fRoom.RoomRight);
			RedrawLayImgPassR(266,  25, 290, 625,   25,  266, fRoom.RoomDown);
		end;
	end
	else
	begin
		RedrawLayImgPassR(0, 0, 240, 600, 0, 0, fRoom);
	end;
end;





procedure TKSRoomView.RedrawLayImgPassR(t, l, b, r, xpofs, ypofs: integer; iRoom: TKSRoom);
var
	x, y: integer;
	row: PKSPixelArray;
	v: TKSPixel;
	upos, vpos: integer;
begin
	if not(Assigned(iRoom)) then
	begin
		Exit;		// the layer was cleared (transparent) before
	end;
	if not(Assigned(iRoom.Passable)) then
	begin
		iRoom.UpdatePassable();
	end;

	for y := t to b - 1 do
	begin
		if ((y < 0) or (y >= fLayHei)) then continue;
		upos := y - ypofs;
		if ((upos < 0) or (upos >= 240)) then continue;
		row := fLayImg[8].ScanLine[y];
		for x := l to r - 1 do
		begin
			if ((x < 0) or (x >= fLayWid)) then continue;
			vpos := (x - xpofs);
			if ((vpos < 0) or (vpos >= 600)) then continue;
			case iRoom.Passable[vpos, upos] of
				KSPASS_IMPASSABLE: v := $7fFF0000;		// red
				KSPASS_INVWALL:    v := $7fFFCF00;		// yellow?
				KSPASS_INVHOLE:    v := $7f00FF00;		// green
				else               v := 0;
			end;
			row[x] := v;
		end;
	end;		// for y
end;





procedure TKSRoomView.RecomposeRoomImg();		// recomposes fRoomImg from fBkgImg and fLayImg[]s
const
	// z-order of the layers, back to front: tiles 0,1,2, objects 4,5, tiles 3, objects 6,7, passability.
	// This is the order of the original KSLC (the Lazarus port had changed it to 0..8).
	LayerSeq: array[0..8] of integer = (0, 1, 2, 4, 5, 3, 6, 7, 8);
var
	i: integer;
	LayerNum: integer;
begin
	// always start from an opaque colour: what is shown never depends on stale pixels
	fRoomImg.Fill(KSColorToPixel(fBkgColor));

	if (Assigned(fRoom) and Assigned(fLevel)) then
	begin
		if (fBkgVis) then
		begin
			fRoomImg.BlendFrom(fBkgImg, 0, 0, fLayWid, fLayHei, 0, 0);
		end;

		for i := 0 to 8 do
		begin
			LayerNum := LayerSeq[i];
			if not(fLayVis[LayerNum]) then
			begin
				continue;
			end;
			fRoomImg.BlendFrom(fLayImg[LayerNum], 0, 0, fLayWid, fLayHei, 0, 0);
		end;
	end;

	fScreenDirty := true;
	fShouldRecompose := false;
end;





procedure TKSRoomView.CrossOutBox(iCanvas: TCanvas; t, l, b, r: integer);
begin
	iCanvas.Brush.Color := Self.Color;//$ffffff;
	iCanvas.FillRect(Rect(l, t, r + 1, b + 1));
	iCanvas.Brush.Color := 0;
	iCanvas.FrameRect(Rect(l, t, r + 1, b + 1));
	iCanvas.MoveTo(l, t);
	iCanvas.LineTo(r, b);
	iCanvas.MoveTo(l, b);
	iCanvas.LineTo(r, t);
end;





function  TKSRoomView.CanvasToLogical(iCanvasPt: TPoint; var oTileCoords: TPoint; var oPixelCoords: TPoint; var oRoom: TKSRoom): boolean;
begin
	// Invaiants:
	//  Result = true when (oRoom = fRoom)
	//  When oRoom <> nil then oTileCoords and oPixelCoords are valid
	
	Result := false;
	if ((iCanvasPt.X < 0) or (iCanvasPt.X >= fLayWid) or (iCanvasPt.Y < 0) or (iCanvasPt.Y >= fLayHei) or not(Assigned(fRoom))) then
	begin
		oRoom := nil;
		Exit;
	end;

	if not(fShowNeighbors) then
	begin
		oRoom := fRoom;
		oTileCoords.X := iCanvasPt.X div 24;
		oPixelCoords.X := iCanvasPt.X mod 24;
		oTileCoords.Y := iCanvasPt.Y div 24;
		oPixelCoords.Y := iCanvasPt.Y mod 24;
		Result := true;
		Exit;
	end;

	if (iCanvasPt.X <= 24) then
	begin
		// left strip:
		if (iCanvasPt.Y <= 25) then
		begin
			oRoom := nil;
		end
		else if (iCanvasPt.Y <= 264) then
		begin
			oRoom := fRoom.RoomLeft;
			oTileCoords.X  := 24;
			oTileCoords.Y  := (iCanvasPt.Y - 25) div 24;
			oPixelCoords.X := iCanvasPt.X;
			oPixelCoords.Y := (iCanvasPt.Y - 25) mod 24;
		end
		else
		begin
			oRoom := nil;
		end;
		Exit;
	end
	else if (iCanvasPt.X = 25) then
	begin
		// left divider
		oRoom := nil;
		Exit;
	end
	else if (iCanvasPt.X <= 624) then
	begin
		// middle horz strip
		if (iCanvasPt.Y < 25) then
		begin
			oRoom := fRoom.RoomUp;
			oTileCoords.X  := (iCanvasPt.X - 25) div 24;
			oPixelCoords.X := (iCanvasPt.X - 25) mod 24;
			oTileCoords.Y  := 9;
			oPixelCoords.Y := iCanvasPt.Y;
		end
		else if (iCanvasPt.Y = 25) then
		begin
			oRoom := nil;
		end
		else if (iCanvasPt.Y <= 264) then
		begin
			oRoom := fRoom;
			oTileCoords.X  := (iCanvasPt.X - 25) div 24;
			oPixelCoords.X := (iCanvasPt.X - 25) div 24;
			oTileCoords.Y  := (iCanvasPt.Y - 25) div 24;
			oPixelCoords.Y := (iCanvasPt.Y - 25) mod 24;
			Result := true;
		end
		else if (iCanvasPt.Y = 265) then
		begin
			oRoom := nil;
		end
		else
		begin
			oRoom := fRoom.RoomDown;
			oTileCoords.X  := (iCanvasPt.X - 25) div 24;
			oPixelCoords.X := (iCanvasPt.X - 25) mod 24;
			oTileCoords.Y  := 0;
			oPixelCoords.Y := iCanvasPt.Y - 266;
		end;
		Exit;
	end
	else if (iCanvasPt.X = 625) then
	begin
		// right divider
		oRoom := nil;
		Exit;
	end
	else
	begin
		// right strip
		if (iCanvasPt.Y <= 25) then
		begin
			oRoom := nil;
		end
		else if (iCanvasPt.Y <= 264) then
		begin
			oRoom := fRoom.RoomRight;
			oTileCoords.X  := 0;
			oTileCoords.Y  := (iCanvasPt.Y - 626) div 24;
			oPixelCoords.X := iCanvasPt.X;
			oPixelCoords.Y := (iCanvasPt.Y - 626) mod 24;
		end
		else
		begin
			oRoom := nil;
		end;
		Exit;
	end
end;





function  TKSRoomView.LogicalToCanvas(iTileCoords, iPixelCoords: TPoint; var oCanvasPt: TPoint): boolean;
begin
	// returns true if oCanvasPt is inside fRoom
	oCanvasPt.X := iTileCoords.X * 24 + iPixelCoords.X;
	oCanvasPt.Y := iTileCoords.Y * 24 + iPixelCoords.Y;
	Result := (
		(oCanvasPt.X >= 0) and
		(oCanvasPt.X < 600) and
		(oCanvasPt.Y >= 0) and
		(oCanvasPt.Y < 239)
	);
	if (fShowNeighbors) then
	begin
		oCanvasPt.X := oCanvasPt.X + 25;
		oCanvasPt.Y := oCanvasPt.Y + 25;
	end;
end;





procedure TKSRoomView.SetCoords(iXPos, iYPos: integer);
begin
	fXPos := iXPos;
	fYPos := iYPos;
end;





procedure TKSRoomView.InvalidateTileset();
begin
	fShouldRedrawLay := true;
	Invalidate();
end;





procedure TKSRoomView.OnVectorChanged(Sender: TObject);
begin
	Invalidate();
end;





procedure TKSRoomView.OnVectorDestroying(Sender: TObject);
var
	i: integer;
begin
	for i := fNumVectors - 1 downto 0 do
	begin
		if (fVector[i] = Sender) then
		begin
			fNumVectors := fNumVectors - 1;
			fVector[i] := fVector[fNumVectors];
			// do not break, continue to search for ALL instances
		end;
	end;		// for i - fVector[]

	Invalidate();
end;





procedure TKSRoomView.CMMouseEnter(var Message: TMessage);
begin
	inherited;
	if (Assigned(fOnMouseEnter)) then
	begin
		fOnMouseEnter(Self);
	end;
end;





procedure TKSRoomView.CMMouseLeave(var Message: TMessage);
begin
	inherited;
	if (Assigned(fOnMouseLeave)) then
	begin
		fOnMouseLeave(Self);
	end;
end;





end.

