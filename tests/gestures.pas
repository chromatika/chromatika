program Gestures;

{$mode objfpc}{$H+}
{$assertions on}

uses PhotoGestures;

var
  G: TPhotoGestures;
  OldX, OldY: Single;
begin
  G := TPhotoGestures.Create;
  try
    G.Layout(400, 600, 800, 1200, 1);
    G.Down(7, 100, 200, 0);
    G.Down(2, 200, 200, 10);
    G.Move(7, 80, 220);
    G.Move(2, 280, 220);
    Assert(G.Zoom = 2);
    Assert((G.X = -120) and (G.Y = -180), 'moving pinch midpoint');
    G.Tick(1000);
    Assert(not G.Comparing);
    G.Up(7, 80, 220, 1100);
    G.Move(2, 270, 240);
    Assert((G.X = -130) and (G.Y = -160), 'pinch to pan');
    G.Up(2, 270, 240, 1200);
    OldX := G.X;
    OldY := G.Y;
    G.Down(0, 160, 200, 1300);
    G.Move(0, 161, 202);
    G.Tick(1799);
    Assert(not G.Comparing);
    G.Tick(1800);
    Assert(G.Comparing);
    G.Move(0, 200, 300);
    G.Up(0, 200, 300, 2100);
    Assert(not G.Comparing and (G.X = OldX) and (G.Y = OldY) and (G.Zoom = 2));
    G.Down(3, 10, 10, 2200);
    G.Move(3, 350, 500);
    G.Tick(2800);
    Assert(not G.Comparing and (G.X = 0) and (G.Y = 0));
    G.Up(3, 350, 500, 3000);
    G.Down(0, 50, 100, 3100);
    G.Up(0, 50, 100, 3160);
    G.Down(0, 55, 105, 3250);
    G.Up(0, 55, 105, 3300);
    Assert((G.Zoom = 1) and (G.X = 0) and (G.Y = 0), 'double tap');
    G.Layout(600, 400, 800, 1200, 2);
    Assert(Abs(G.X - 166.6667) < 0.01);
    G.Down(1, 200, 200, 3500);
    G.Down(2, 220, 200, 3600);
    G.Move(2, 470, 200);
    Assert(G.Zoom = 5);
    G.Move(2, 201, 200);
    Assert(G.Zoom = 1);
    G.Cancel;
    G.Tick(4500);
    Assert(not G.Comparing);
    G.Layout(400, 600, 800, 1200, 1);
    G.Wheel(180, 280, 4);
    OldX := G.X;
    OldY := G.Y;
    G.Rotate;
    Assert((G.QuarterTurns = 1) and (G.Zoom = 4));
    Assert(Abs(G.Width - 1600) < 0.01);
    Assert(Abs((200 - G.X) / G.Width - (300 - OldY) / 2400) < 0.0001);
    Assert(Abs((300 - G.Y) / G.Height - (1 - (200 - OldX) / 1600)) < 0.0001);
    G.Rotate;
    G.Rotate;
    G.Rotate;
    Assert((G.QuarterTurns = 0) and (Abs(G.X - OldX) < 0.01) and (Abs(G.Y - OldY) < 0.01));
    G.Rotate;
    G.Down(1, 100, 100, 5000);
    G.Up(1, 100, 100, 5070);
    G.Down(1, 100, 100, 5170);
    G.Up(1, 100, 100, 5240);
    Assert((G.QuarterTurns = 1) and (G.Zoom = 1));
    Assert((Abs(G.Width - 400) < 0.01) and (Abs(G.Y - 166.6667) < 0.01));
    G.Wheel(200, 300, 2);
    G.Down(2, 200, 300, 5500);
    G.Move(2, 1000, 1200);
    Assert((G.X = 0) and (Abs(G.Y - 33.3333) < 0.01), 'rotated bounds');
    G.Up(2, 1000, 1200, 5600);
    G.Layout(600, 400, 800, 1200, 1);
    Assert((G.QuarterTurns = 1) and (G.Zoom = 2) and (G.Width = 1200));
    G.Down(0, 220, 210, 6000);
    G.Tick(6600);
    Assert(G.Comparing);
    G.Down(0, 270, 200, 7200);
    Assert(not G.Comparing, 'pointer reused after cancel');
    WriteLn('Gesture tests passed');
  finally
    G.Free;
  end;
end.
