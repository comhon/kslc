unit uKSGraphic;

{
  TKSImage - an image asset (tileset, gradient, object, ...) held as a TKSPixMap.

  This replaces the former TLazIntfImage based implementation. Pixels live in plain
  memory ($AARRGGBB, see uKSPixMap), loading a PNG happens exactly once (uKSImageIO) and
  drawing never converts pixel by pixel.

  The unit still talks to the GUI (TCanvas) for Draw(); everything else can be done on
  the pixmap directly (Pix), which is what the renderer and the merger do.
}

{$I ksdefs.inc}

interface

uses
  Classes, SysUtils, Graphics, uKSPixMap, uKSImageIO;

type
  { How the colours of a PNG are interpreted when loading:
      kpmSprite  tilesets and objects: a PNG with a real alpha channel keeps it; a PNG without
                 one (RGB, palette, grey) gets the old KS rule "magenta = transparent,
                 everything else opaque".
      kpmOpaque  gradients: alpha is thrown away, like the original did. }
  TKSPNGMode = (kpmSprite, kpmOpaque);

  TKSImage = class
  private
    FPix: TKSPixMap;
    FCache: TBitmap;        // screen copy for Draw(), rebuilt when Pix or the back colour changed
    FCacheBack: LongWord;   // RGB the cache was composed on
    FCacheValid: Boolean;
    function  GetWidth: Integer;
    function  GetHeight: Integer;
    function  GetEmpty: Boolean;
  public
    constructor Create; overload;
    constructor Create(AWidth, AHeight: Integer); overload;
    destructor Destroy; override;

    { Raises an exception when the file is missing or not a readable PNG; the image is then empty. }
    procedure LoadFromPNGFile(const AFileName: string; AMode: TKSPNGMode = kpmSprite);
    { Makes the image fully transparent, the size stays. }
    procedure Clear;
    { Call after changing Pix directly, so a cached screen copy is not shown any more. }
    procedure Changed;

    { Source-over blend of AKSImage at (XPos,YPos); clipped. }
    procedure AddLayer(AKSImage: TKSImage; XPos, YPos: Integer);

    { Draws the image onto the canvas, composed over the canvas' current Brush.Color
      (every caller fills the area with that colour just before). }
    procedure Draw(ACanvas: TCanvas; XPos, YPos: Integer);
    { Same, with an explicit background colour (a TColor, system colours are resolved). }
    procedure DrawOver(ACanvas: TCanvas; XPos, YPos: Integer; ABack: TColor);

    property Pix: TKSPixMap read FPix;
    property Width: Integer read GetWidth;
    property Height: Integer read GetHeight;
    property Empty: Boolean read GetEmpty;
  end;

{ TColor -> opaque $FFRRGGBB (system colours resolved). }
function KSColorToPixel(AColor: TColor): TKSPixel;

implementation

function KSColorToPixel(AColor: TColor): TKSPixel;
var
  c: LongWord;
begin
  c := LongWord(ColorToRGB(AColor));
  Result := KSMakePixel(255, Byte(c), Byte(c shr 8), Byte(c shr 16));
end;

{ TKSImage }

constructor TKSImage.Create;
begin
  inherited Create;
  FPix := TKSPixMap.Create(0, 0);
end;

constructor TKSImage.Create(AWidth, AHeight: Integer);
begin
  inherited Create;
  FPix := TKSPixMap.Create(AWidth, AHeight);
end;

destructor TKSImage.Destroy;
begin
  FCache.Free;
  FPix.Free;
  inherited Destroy;
end;

function TKSImage.GetWidth: Integer;
begin
  Result := FPix.Width;
end;

function TKSImage.GetHeight: Integer;
begin
  Result := FPix.Height;
end;

function TKSImage.GetEmpty: Boolean;
begin
  Result := FPix.Empty;
end;

procedure TKSImage.Changed;
begin
  FCacheValid := False;
end;

procedure TKSImage.LoadFromPNGFile(const AFileName: string; AMode: TKSPNGMode);
var
  hasAlpha: Boolean;
begin
  FCacheValid := False;
  try
    KSLoadPNGFile(AFileName, FPix, hasAlpha);
  except
    FPix.SetSize(0, 0);
    raise;
  end;
  case AMode of
    kpmOpaque:
      FPix.MakeOpaque;
    kpmSprite:
      if not hasAlpha then
      begin
        // original KSLC (CreatePNGAlpha): RGB / palette PNGs have no alpha, magenta is the key
        FPix.MakeOpaque;
        FPix.ApplyColorKey(KS_PIX_MAGENTA);
      end;
  end;
end;

procedure TKSImage.Clear;
begin
  FPix.Clear;
  FCacheValid := False;
end;

procedure TKSImage.AddLayer(AKSImage: TKSImage; XPos, YPos: Integer);
begin
  if (AKSImage = nil) or (AKSImage = Self) then Exit;
  FPix.BlendFrom(AKSImage.FPix, 0, 0, AKSImage.Width, AKSImage.Height, XPos, YPos);
  FCacheValid := False;
end;

procedure TKSImage.Draw(ACanvas: TCanvas; XPos, YPos: Integer);
begin
  DrawOver(ACanvas, XPos, YPos, ACanvas.Brush.Color);
end;

procedure TKSImage.DrawOver(ACanvas: TCanvas; XPos, YPos: Integer; ABack: TColor);
var
  back: TKSPixel;
  tmp: TKSPixMap;
begin
  if FPix.Empty then Exit;
  back := KSColorToPixel(ABack);
  if not (FCacheValid and (FCacheBack = back)) then
  begin
    tmp := TKSPixMap.Create(FPix.Width, FPix.Height);
    try
      tmp.Fill(back);
      tmp.BlendFrom(FPix, 0, 0, FPix.Width, FPix.Height, 0, 0);
      if FCache = nil then FCache := TBitmap.Create;
      KSPixMapToBitmap(tmp, FCache);
    finally
      tmp.Free;
    end;
    FCacheBack := back;
    FCacheValid := True;
  end;
  ACanvas.Draw(XPos, YPos, FCache);
end;

end.
