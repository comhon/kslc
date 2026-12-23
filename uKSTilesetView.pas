unit uKSTilesetView;

{$I ksdefs.inc}

interface

uses
	Messages,
	SysUtils,
	Classes,
	Types,
	Controls,
	Graphics,
	uKSPixMap,
	uKSImageIO,
	uKSGraphic,
	uKSRepresentations,
	uVectors;





type
	TKSTilesetView = class(TGraphicControl)
	protected
		fTileset: TKSTileset;
		fNumVectors, fCapVectors: integer;
		fVector: array of TVGObject;
		fBgColor1: TColor;
		fBgColor2: TColor;

		fShouldRedrawTileset: boolean;

		fOnMouseLeave: TNotifyEvent;
		fOnMouseEnter: TNotifyEvent;

		fBgPix: TKSPixMap;		// the checkerboard behind the tileset
		bmpBackground: TBitmap;		// the same as a bitmap (design time only)
		imgTileset: TKSImage;		// checkerboard + tileset, opaque
		fBuffer: TBitmap;		// double buffer, kept between paints

		procedure fSetTileset(iTileset: TKSTileset);
		procedure fSetBgColor1(iVal: TColor);
		procedure fSetBgColor2(iVal: TColor);

		procedure RedrawTileset();
		procedure UpdateBackground();

		procedure Paint(); override;

		procedure OnVectorChanged(Sender: TObject);
		procedure OnVectorDestroying(Sender: TObject);

		procedure CMMouseEnter(var Message: TMessage); message CM_MOUSEENTER;
		procedure CMMouseLeave(var Message: TMessage); message CM_MOUSELEAVE;

		property Width;
		property Height;
		
	public

		constructor Create(AOwner: TComponent); override;
		destructor Destroy(); override;
		procedure Clear();

		procedure RegVector(iVector: TVGObject);
		procedure RegUniqueVector(iVector: TVGObject);
		procedure RemVector(iVector: TVGObject);

		procedure InvalidateTileset();

		property Tileset: TKSTileset read fTileset write fSetTileset;

	published

		property BgColor1: TColor read fBgColor1 write fSetBgColor1;
		property BgColor2: TColor read fBgColor2 write fSetBgColor2;

		property OnMouseEnter: TNotifyEvent read fOnMouseEnter write fOnMouseEnter;
		property OnMouseLeave: TNotifyEvent read fOnMouseLeave write fOnMouseLeave;

		property Align;
		property Anchors;
		property OnMouseDown;
		property OnMouseUp;
		property OnMouseMove;
	end;





procedure Register();


























implementation





procedure Register();
begin
	RegisterComponents('KSLC', [TKSTilesetView]);
end;





///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
// TKSTilesetView:

constructor TKSTilesetView.Create(AOwner: TComponent);
begin
	inherited Create(AOwner);

	fTileset := nil;
	fNumVectors := 0;
	fCapVectors := 0;
	Width := 384;
	Height := 192;
	Constraints.MinHeight := Height;
	Constraints.MaxHeight := Height;
	Constraints.MinWidth := Width;
	Constraints.MaxWidth := Width;

	// offscreen tileset buffer:
	imgTileset:=TKSImage.Create(Width,Height);

	// background buffer:
	fBgPix := TKSPixMap.Create(Width, Height);
	bmpBackground := TBitmap.Create();
	fBuffer := TBitmap.Create();

	fBgColor1 := $1A4653;
	BgColor2 := $174A59;
end;





destructor TKSTilesetView.Destroy();
begin
	fBuffer.Free();
	bmpBackground.Free();
	fBgPix.Free();
	imgTileset.Free();
	inherited Destroy();
end;





procedure TKSTilesetView.Clear();
begin
	fNumVectors := 0;
	fCapVectors := 0;
	SetLength(fVector, 0);
	fShouldRedrawTileset := true;
end;





procedure TKSTilesetView.fSetTileset(iTileset: TKSTileset);
begin
	if (fTileset = iTileset) then
	begin
		Exit;
	end;
	fTileset := iTileset;
	fShouldRedrawTileset := true;
	Invalidate();
end;





procedure TKSTilesetView.RedrawTileset();
begin
	if (Assigned(fTileset) and Assigned(fTileset.Img)) then
	begin
		imgTileset.Pix.CopyFrom(fBgPix, 0, 0, fBgPix.Width, fBgPix.Height, 0, 0);
		imgTileset.Changed();
		imgTileset.AddLayer(fTileset.Img, 0, 0);
	end;
	fShouldRedrawTileset := false;
end;





procedure TKSTilesetView.fSetBgColor1(iVal: TColor);
begin
	if (fBgColor1 = iVal) then
	begin
		Exit;
	end;
	fBgColor1 := iVal;
	UpdateBackground();
end;





procedure TKSTilesetView.fSetBgColor2(iVal: TColor);
begin
	if (fBgColor2 = iVal) then
	begin
		Exit;
	end;
	fBgColor2 := iVal;
	UpdateBackground();
end;





procedure TKSTilesetView.UpdateBackground();
var
	p1, p2: TKSPixel;
	row: PKSPixelArray;
	x, y: integer;
begin
	p1 := KSColorToPixel(fBgColor1);
	p2 := KSColorToPixel(fBgColor2);
	// 6 x 6 pixel checkerboard
	for y := 0 to fBgPix.Height - 1 do
	begin
		row := fBgPix.ScanLine[y];
		for x := 0 to fBgPix.Width - 1 do
		begin
			if (((x div 6) + (y div 6)) mod 2 = 0) then
			begin
				row[x] := p1;
			end
			else
			begin
				row[x] := p2;
			end;
		end;
	end;		// for y
	KSPixMapToBitmap(fBgPix, bmpBackground);

	fShouldRedrawTileset := true;

	Invalidate();
end;





procedure TKSTilesetView.Paint();
var
	i: integer;
begin
	if (csDesigning in ComponentState) then
	begin
		Canvas.Draw(0, 0, bmpBackground);
		Canvas.Brush.Color := 0;
		Canvas.FrameRect(Rect(0, 0, Width, Height));
		Exit;
	end;
	if (not(Assigned(fTileset)) or not(Assigned(fTileset.Img))) then
	begin
		Canvas.Brush.Color := Color;
		Canvas.FillRect(Rect(0, 0, Width, Height));
		Exit;
	end;

	if (fShouldRedrawTileset) then
	begin
		RedrawTileset();
	end;

	if ((fBuffer.Width <> imgTileset.Width) or (fBuffer.Height <> imgTileset.Height)) then
	begin
		KSBitmapSetSize(fBuffer, imgTileset.Width, imgTileset.Height);
	end;
	imgTileset.Draw(fBuffer.Canvas, 0, 0);		// opaque, the back colour does not matter

	for i := 0 to fNumVectors - 1 do
	begin
		fVector[i].Draw(fBuffer.Canvas);
	end;

	Canvas.Draw(0, 0, fBuffer);
end;





procedure TKSTilesetView.OnVectorChanged(Sender: TObject);
begin
	Invalidate();
end;





procedure TKSTilesetView.OnVectorDestroying(Sender: TObject);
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





procedure TKSTilesetView.CMMouseEnter(var Message: TMessage);
begin
	inherited;
	if (Assigned(fOnMouseEnter)) then
	begin
		fOnMouseEnter(Self);
	end;
end;





procedure TKSTilesetView.CMMouseLeave(var Message: TMessage);
begin
	inherited;
	if (Assigned(fOnMouseLeave)) then
	begin
		fOnMouseLeave(Self);
	end;
end;





procedure TKSTilesetView.RegVector(iVector: TVGObject);
var
	cap: integer;
begin
	if (fNumVectors >= fCapVectors) then
	begin
		cap := fNumVectors + fNumVectors div 4 + 4;		// 4, 9, 15, 22, ...
		SetLength(fVector, cap);
		fCapVectors := cap;
	end;
	fVector[fNumVectors] := iVector;

	iVector.OnChanged.Add(OnVectorChanged);
	iVector.OnDestroying.Add(OnVectorDestroying);

	fNumVectors := fNumVectors + 1;
	Invalidate();
end;






procedure TKSTilesetView.RegUniqueVector(iVector: TVGObject);
var
	cap: integer;
	i: integer;
begin
	for i := 0 to fNumVectors - 1 do
	begin
		if (fVector[i] = iVector) then
		begin
			Exit;
		end;
	end;

	if (fNumVectors >= fCapVectors) then
	begin
		cap := fNumVectors + fNumVectors div 4 + 4;		// 4, 9, 15, 22, ...
		SetLength(fVector, cap);
		fCapVectors := cap;
	end;
	fVector[fNumVectors] := iVector;

	iVector.OnChanged.Add(OnVectorChanged);
	iVector.OnDestroying.Add(OnVectorDestroying);

	fNumVectors := fNumVectors + 1;
	Invalidate();
end;






procedure TKSTilesetView.RemVector(iVector: TVGObject);
var
	i: integer;
begin
	for i := 0 to fNumVectors - 1 do
	begin
		if (fVector[i] = iVector) then
		begin
			fNumVectors := fNumVectors - 1;
			fVector[i] := fVector[fNumVectors];

			// TODO: remove Vector registration
			
			Exit;
		end;
	end;
end;





procedure TKSTilesetView.InvalidateTileset();
begin
	fShouldRedrawTileset := true;
	Invalidate();
end;





end.
