unit PhotoView;

{$mode objfpc}{$H+}

interface

implementation

uses Classes, SysUtils, Math, CastleWindow, CastleUIControls, CastleControls,
  {$ifdef ANDROID} CastleMessaging, CastleStringUtils, {$endif}
  CastleImages, CastleKeysMouse, CastleColors, CastleVectors, HaldClut, PhotoGestures;

const
  Names: array[0..4] of string = ('Original', 'Chrome', 'Warm', 'Cool', 'Landscape');
  Files: array[1..4] of string = ('chrome', 'warm', 'everyday', 'landscape');
  OpenAction = 5;
  SaveAction = 6;
  {$ifdef ANDROID}
  ShareAction = 7;
  RotateAction = 8;
  {$else}
  RotateAction = 7;
  {$endif}
  Actions: array[OpenAction..RotateAction] of string =
    ('Open', 'Save', {$ifdef ANDROID} 'Share', {$endif} 'Rotate');
  PreviewLimit = 1600;

type
  TPhotoView = class(TCastleView)
  private
    Gestures: TPhotoGestures;
    Photos, Thumbs: array[0..4] of TCastleImageControl;
    Profiles: array[1..4] of TRGBAlphaImage;
    Titles: array[0..4] of TCastleLabel;
    Toolbar, Highlight, Notice: TCastleRectangleControl;
    Buttons: array[OpenAction..RotateAction] of TCastleRectangleControl;
    Labels: array[OpenAction..RotateAction] of TCastleLabel;
    Status: TCastleLabel;
    Selected, Pending: Integer;
    ButtonFinger: Cardinal;
    Bar, ActionTop, Density: Single;
    Busy: Boolean;
    NoticeUntil: QWord;
    {$ifdef ANDROID}
    LastResult: QWord;
    {$else}
    SourceUrl: string;
    {$endif}
    procedure Notify(const Text: string; Working: Boolean = False);
    procedure OpenPhoto;
    procedure ExportPhoto(Share: Boolean);
    procedure SetPhoto(Image: TRGBAlphaImage);
    procedure SafeBorderChanged(Sender: TObject);
    {$ifdef ANDROID}
    function Received(const Parts: TCastleStringList; const Data: TMemoryStream): Boolean;
    {$endif}
    function ButtonAt(const P: TVector2): Integer;
    procedure SelectProfile(Index: Integer);
    procedure SyncPhoto;
  public
    procedure Start; override;
    procedure Stop; override;
    procedure Pause; override;
    procedure Resize; override;
    procedure Update(const SecondsPassed: Single; var HandleInput: Boolean); override;
    function Press(const Event: TInputPressRelease): Boolean; override;
    function Release(const Event: TInputPressRelease): Boolean; override;
    function Motion(const Event: TInputMotion): Boolean; override;
  end;

var
  Window: TCastleWindow;

procedure TPhotoView.Start;
var
  I: Integer;
  Background: TCastleRectangleControl;
begin
  inherited;
  Background := TCastleRectangleControl.Create(FreeAtStop);
  Background.FullSize := True;
  Background.Color := Vector4(0.06, 0.065, 0.07, 1);
  BorderColor := Background.Color;
  ClipChildren := True;
  InsertFront(Background);
  for I := 0 to High(Photos) do
  begin
    Photos[I] := TCastleImageControl.Create(FreeAtStop);
    Photos[I].Stretch := True;
    Photos[I].Exists := False;
    InsertFront(Photos[I]);
  end;
  for I := Low(Profiles) to High(Profiles) do
    Profiles[I] := LoadProfile('castle-data:/' + Files[I] + '.png');
  Toolbar := TCastleRectangleControl.Create(FreeAtStop);
  Toolbar.WidthFraction := 1;
  Toolbar.Color := Vector4(0.09, 0.095, 0.1, 1);
  InsertFront(Toolbar);
  Highlight := TCastleRectangleControl.Create(FreeAtStop);
  Highlight.Color := Vector4(0.43, 0.91, 0.8, 1);
  Toolbar.InsertFront(Highlight);
  for I := 0 to High(Titles) do
  begin
    Thumbs[I] := TCastleImageControl.Create(FreeAtStop);
    Thumbs[I].Stretch := True;
    Toolbar.InsertFront(Thumbs[I]);
    Titles[I] := TCastleLabel.Create(FreeAtStop);
    Titles[I].Caption := Names[I];
    Toolbar.InsertFront(Titles[I]);
  end;
  for I := Low(Actions) to High(Actions) do
  begin
    Buttons[I] := TCastleRectangleControl.Create(FreeAtStop);
    Buttons[I].Color := Vector4(0.18, 0.2, 0.21, 1);
    Toolbar.InsertFront(Buttons[I]);
    Labels[I] := TCastleLabel.Create(FreeAtStop);
    Labels[I].Caption := Actions[I];
    Labels[I].Color := White;
    Buttons[I].InsertFront(Labels[I]);
  end;
  Buttons[OpenAction].Color := Highlight.Color;
  Labels[OpenAction].Color := Toolbar.Color;
  Notice := TCastleRectangleControl.Create(FreeAtStop);
  Notice.Color := Toolbar.Color;
  Notice.Exists := False;
  InsertFront(Notice);
  Status := TCastleLabel.Create(FreeAtStop);
  Status.Color := White;
  Notice.InsertFront(Status);
  Pending := -1;
  Selected := 2;
  Container.OnSafeBorderChanged := @SafeBorderChanged;
  SetPhoto(LoadImage('castle-data:/plant.jpg', [TRGBAlphaImage]) as TRGBAlphaImage);
  {$ifdef ANDROID}
  Messaging.OnReceive.Add(@Received);
  Messaging.Send(['chromatika-ready']);
  {$else}
  SourceUrl := 'castle-data:/plant.jpg';
  {$endif}
end;

procedure TPhotoView.Stop;
var
  I: Integer;
begin
  Container.OnSafeBorderChanged := nil;
  {$ifdef ANDROID}
  Messaging.OnReceive.Remove(@Received);
  {$endif}
  for I := Low(Profiles) to High(Profiles) do FreeAndNil(Profiles[I]);
  FreeAndNil(Gestures);
  inherited;
end;

procedure TPhotoView.Pause;
begin
  if Gestures <> nil then Gestures.Cancel;
  Pending := -1;
  inherited;
end;

procedure TPhotoView.SelectProfile(Index: Integer);
begin
  if (Index > 0) and (Photos[Index].Image = nil) then
    Photos[Index].Image := ApplyProfile(Photos[0].Image as TRGBAlphaImage, Profiles[Index]);
  Selected := Index;
end;

procedure TPhotoView.SetPhoto(Image: TRGBAlphaImage);
var
  I, Side: Integer;
  Small: TRGBAlphaImage;
begin
  Photos[0].Image := Image;
  for I := 1 to High(Photos) do Photos[I].Image := nil;
  Side := Min(Image.Width, Image.Height);
  Small := Image.MakeExtracted((Image.Width - Side) div 2,
    (Image.Height - Side) div 2, Side, Side) as TRGBAlphaImage;
  try
    Small.Resize(192, 192);
  except
    Small.Free;
    raise;
  end;
  Thumbs[0].Image := Small;
  for I := Low(Profiles) to High(Profiles) do
    Thumbs[I].Image := ApplyProfile(Small, Profiles[I]);
  SelectProfile(Selected);
  FreeAndNil(Gestures);
  Gestures := TPhotoGestures.Create;
  Notify('');
  Resize;
end;

procedure TPhotoView.Notify(const Text: string; Working: Boolean);
begin
  Busy := Working;
  Status.Caption := Text;
  NoticeUntil := GetTickCount64 + 3000;
  Notice.Exists := Text <> '';
end;

procedure TPhotoView.OpenPhoto;
{$ifndef ANDROID}
var
  Url: string;
  Image: TRGBAlphaImage;
{$endif}
begin
  Gestures.Cancel;
  {$ifdef ANDROID}
  Notify('Opening...', True);
  Messaging.Send(['chromatika-open']);
  {$else}
  Url := '';
  if not Window.FileDialog('Open photo', Url, True,
    'Images|*.jpg;*.jpeg;*.png;*.bmp;*.tif;*.tiff|All files|*') then Exit;
  try
    Image := LoadImage(Url, [TRGBAlphaImage]) as TRGBAlphaImage;
    if Max(Image.Width, Image.Height) > PreviewLimit then
      if Image.Width >= Image.Height then Image.Resize(PreviewLimit, 0)
      else Image.Resize(0, PreviewLimit);
    SetPhoto(Image);
    SourceUrl := Url;
  except
    on E: Exception do Notify('Cannot open photo');
  end;
  {$endif}
end;

procedure TPhotoView.ExportPhoto(Share: Boolean);
{$ifdef ANDROID}
var
  Profile, Mode: string;
{$else}
var
  Url: string;
  Image, Filtered: TRGBAlphaImage;
{$endif}
begin
  Gestures.Cancel;
  {$ifdef ANDROID}
  if Selected = 0 then Profile := 'original' else Profile := Files[Selected];
  if Share then Mode := 'share' else Mode := 'save';
  if Share then Notify('Preparing photo...', True) else Notify('Saving...', True);
  Messaging.Send(['chromatika-export', Profile, IntToStr(Gestures.QuarterTurns), Mode]);
  {$else}
  Url := 'Chromatika.png';
  if not Window.FileDialog('Save photo', Url, False, 'PNG|*.png|JPEG|*.jpg;*.jpeg') then Exit;
  if ExtractFileExt(Url) = '' then Url := Url + '.png';
  try
    Image := LoadImage(SourceUrl, [TRGBAlphaImage]) as TRGBAlphaImage;
    try
      if Selected > 0 then
      begin
        Filtered := ApplyProfile(Image, Profiles[Selected]);
        Image.Free;
        Image := Filtered;
      end;
      Image.Rotate(Gestures.QuarterTurns);
      SaveImage(Image, Url);
    finally
      Image.Free;
    end;
    Notify('Photo saved');
  except
    on E: Exception do Notify('Cannot save photo');
  end;
  {$endif}
end;

{$ifdef ANDROID}
function TPhotoView.Received(const Parts: TCastleStringList; const Data: TMemoryStream): Boolean;
var
  W, H: Integer;
  Number: QWord;
  Image: TRGBAlphaImage;
begin
  if Parts.Count = 0 then Exit(False);
  Result := True;
  if Parts[0] = 'chromatika-loading' then
  begin
    Notify('Opening...', True);
    Exit;
  end;
  if Parts[0] <> 'chromatika-result' then Exit(False);
  if (Parts.Count < 3) or not TryStrToQWord(Parts[1], Number) then Exit;
  try
    if Number <= LastResult then Exit;
    LastResult := Number;
    case Parts[2] of
      'chromatika-saved': Notify('Photo saved');
      'chromatika-cancel': Notify('');
      'chromatika-error': Notify('Cannot open photo');
      'chromatika-export-error': Notify('Cannot export photo');
      'chromatika-photo':
        begin
          if (Parts.Count <> 5) or (Data = nil) or
            not TryStrToInt(Parts[3], W) or not TryStrToInt(Parts[4], H) or
            (W < 1) or (W > PreviewLimit) or (H < 1) or (H > PreviewLimit) or
            (Data.Size <> W * H * 4) then
            Notify('Cannot open photo')
          else
          begin
            Image := TRGBAlphaImage.Create(W, H);
            Move(Data.Memory^, Image.RawPixels^, Data.Size);
            SetPhoto(Image);
          end;
        end;
      else Exit(False);
    end;
  finally
    Messaging.Send(['chromatika-result-seen', Parts[1]]);
  end;
end;
{$endif}

procedure TPhotoView.SafeBorderChanged(Sender: TObject);
var
  Safe: TBorder;
begin
  { Repeated inset reports must not interrupt a pinch or a pending tap. }
  Safe := Container.SafeBorder;
  if (Safe.Left <> Border.Left) or (Safe.Right <> Border.Right) or
    (Safe.Top <> Border.Top) or (Safe.Bottom <> Border.Bottom) then Resize;
end;

procedure TPhotoView.Resize;
var
  I: Integer;
  W, H, Size, Side, Cell, Gap, ButtonW, ButtonH, Limit: Single;

  procedure PlaceButton(Button: TCastleRectangleControl; Title: TCastleLabel; X: Single);
  begin
    Button.Width := ButtonW;
    Button.Height := ButtonH;
    Button.Translation := Vector2(X, Gap * 1.5);
    Title.FontSize := Size * 1.25;
    Title.Translation := Vector2((ButtonW - Title.EffectiveWidth) / 2,
      (ButtonH - Title.EffectiveHeight) / 2);
  end;

begin
  inherited;
  if (Gestures = nil) or (Status = nil) then Exit;
  Border.Assign(Container.SafeBorder);
  W := EffectiveWidthForChildren;
  H := EffectiveHeightForChildren;
  Density := Max(1.0, Container.Dpi / 160);
  if (W < 1) or (H < 1) then Exit;
  Size := Min(Min(W / 32, 14 * Density), H / 26);
  Gap := Size * 0.68;
  ButtonH := Max(Size * 3.4, Min(48 * Density, H * 0.12));
  ButtonW := (W - Gap) / Length(Actions) - Gap;
  ActionTop := 2.5 * Gap + ButtonH;
  Cell := W / 5;
  Limit := Min(W * 0.165, H * 0.115);
  Side := Min(Limit, 6 * Size);
  Bar := ActionTop + Size * 1.9 + Side + Gap;
  Toolbar.Height := Bar;
  Highlight.Width := Side + Size * 0.34;
  Highlight.Height := Highlight.Width;
  for I := 0 to High(Titles) do
  begin
    Thumbs[I].Width := Side;
    Thumbs[I].Height := Side;
    Thumbs[I].Translation := Vector2(Cell * (I + 0.5) - Side / 2, Bar - Gap - Side);
    Titles[I].FontSize := Size;
    Titles[I].Translation := Vector2(Cell * (I + 0.5) - Titles[I].EffectiveWidth / 2,
      ActionTop + Size * 0.15);
  end;
  Status.FontSize := Size * 1.1;
  for I := Low(Actions) to High(Actions) do
    PlaceButton(Buttons[I], Labels[I], Gap + (I - OpenAction) * (ButtonW + Gap));
  Pending := -1;
  Gestures.Layout(W, H - Bar, Photos[0].Image.Width, Photos[0].Image.Height, Density);
  SyncPhoto;
end;

procedure TPhotoView.SyncPhoto;
var
  I, VisibleIndex: Integer;
  Photo: TCastleImageControl;
begin
  VisibleIndex := Selected;
  if Gestures.Comparing then VisibleIndex := 0;
  for I := 0 to High(Photos) do
  begin
    Photos[I].Exists := I = VisibleIndex;
    Thumbs[I].Rotation := -Gestures.QuarterTurns * Pi / 2;
    if I = VisibleIndex then Titles[I].Color := Vector4(0.43, 0.91, 0.8, 1)
    else Titles[I].Color := White;
  end;
  Highlight.Translation := Thumbs[VisibleIndex].Translation -
    Vector2(1, 1) * ((Highlight.Width - Thumbs[VisibleIndex].Width) / 2);
  Photo := Photos[VisibleIndex];
  Photo.Rotation := -Gestures.QuarterTurns * Pi / 2;
  if Odd(Gestures.QuarterTurns) then
  begin
    Photo.Width := Gestures.Height;
    Photo.Height := Gestures.Width;
  end else
  begin
    Photo.Width := Gestures.Width;
    Photo.Height := Gestures.Height;
  end;
  Photo.Translation := Vector2(Gestures.X + (Gestures.Width - Photo.Width) / 2,
    Gestures.Y + Bar + (Gestures.Height - Photo.Height) / 2);
  if not Busy and (GetTickCount64 >= NoticeUntil) then Notice.Exists := False;
  if Notice.Exists then
  begin
    Notice.Width := Status.EffectiveWidth + 2 * Status.FontSize;
    Notice.Height := Status.EffectiveHeight + Status.FontSize;
    Notice.Translation := Vector2((EffectiveWidthForChildren - Notice.Width) / 2, Bar + Status.FontSize);
    Status.Translation := Vector2(Status.FontSize, Status.FontSize / 2);
  end;
end;

procedure TPhotoView.Update(const SecondsPassed: Single; var HandleInput: Boolean);
begin
  inherited;
  Gestures.Tick(GetTickCount64);
  SyncPhoto;
end;

function TPhotoView.ButtonAt(const P: TVector2): Integer;
var
  W: Single;
begin
  Result := -1;
  W := EffectiveWidthForChildren;
  if (P.X < 0) or (P.X >= W) or (P.Y >= Bar) or (P.Y < 0) then Exit;
  if P.Y >= ActionTop then
    Result := EnsureRange(Trunc(P.X * 5 / W), 0, 4)
  else Result := OpenAction + EnsureRange(Trunc(P.X * Length(Actions) / W),
    0, High(Actions) - OpenAction);
end;

function TPhotoView.Press(const Event: TInputPressRelease): Boolean;
var
  P: TVector2;
begin
  Result := True;
  if Event.IsMouseButton(buttonLeft) then
  begin
    if not RenderRect.Contains(Event.Position) then Exit(False);
    P := ContainerToLocalPosition(Event.Position);
    if P.Y < Bar then
    begin
      Pending := ButtonAt(P);
      ButtonFinger := Event.FingerIndex;
    end
    else
    begin
      Pending := -1;
      Gestures.Down(Event.FingerIndex, P.X, P.Y - Bar, GetTickCount64);
    end;
  end else if Event.MouseWheel in [mwUp, mwDown] then
  begin
    P := ContainerToLocalPosition(Event.Position);
    Gestures.Wheel(P.X, P.Y - Bar, Power(1.2, Event.MouseWheelScroll));
  end else if Event.IsKey(keyPlus) or Event.IsKey(keyEqual) or Event.IsKey(keyNumpadPlus) then
    Gestures.Wheel(EffectiveWidthForChildren / 2, (EffectiveHeightForChildren - Bar) / 2, 1.2)
  else if Event.IsKey(keyMinus) or Event.IsKey(keyNumpadMinus) then
    Gestures.Wheel(EffectiveWidthForChildren / 2, (EffectiveHeightForChildren - Bar) / 2, 1 / 1.2)
  else Result := inherited;
end;

function TPhotoView.Motion(const Event: TInputMotion): Boolean;
var
  P: TVector2;
begin
  Result := buttonLeft in Event.Pressed;
  if Result then
  begin
    P := ContainerToLocalPosition(Event.Position);
    Gestures.Move(Event.FingerIndex, P.X, P.Y - Bar);
  end else Result := inherited;
end;

function TPhotoView.Release(const Event: TInputPressRelease): Boolean;
var
  P: TVector2;
begin
  Result := Event.IsMouseButton(buttonLeft);
  if Result then
  begin
    P := ContainerToLocalPosition(Event.Position);
    Gestures.Up(Event.FingerIndex, P.X, P.Y - Bar, GetTickCount64);
    if (Pending >= 0) and (ButtonFinger = Event.FingerIndex) then
    begin
      if not Busy and (ButtonAt(P) = Pending) then
      begin
        if Pending = RotateAction then Gestures.Rotate
        else if Pending = OpenAction then OpenPhoto
        else if Pending = SaveAction then ExportPhoto(False)
        {$ifdef ANDROID}
        else if Pending = ShareAction then ExportPhoto(True)
        {$endif}
        else SelectProfile(Pending);
      end;
      Pending := -1;
    end;
    SyncPhoto;
  end else Result := inherited;
end;

procedure Initialize;
begin
  Window.Container.View := TPhotoView.Create(Application);
end;

initialization
  Application.OnInitialize := @Initialize;
  Window := TCastleWindow.Create(Application);
  Application.MainWindow := Window;
  Window.Width := 480;
  Window.Height := 800;
  Window.ParseParameters;
end.
