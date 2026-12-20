unit KM_Particles;
{$I KaM_Remake.inc}
interface
  uses
    KM_Defaults,
    KM_Points,
    KM_WeatherTypes,
    KM_CommonTypes, KM_CommonClasses,
    KM_TerrainTypes,
    KM_ResTypes;

type
  TKMParticlesCollection = class
    private
      fCount : Integer;
      fCounter : Cardinal;
      fParticles : TKMParticles;
      ParticlesAnims : array of TKMAnimation;
    protected
    public
      constructor Create;
      procedure Add(aStartPos, aSpeed : TKMPointF; aLifeTime : Cardinal; aRX : TRXType; var aAnimation : TKMAnimation; aInFront : Boolean = false);
      procedure AddSnow(aStartPos : TKMPointF);
      procedure AddRain(aStartPos : TKMPointF);
      procedure AddWhiteLightning(aStartPos : TKMPointF);
      procedure AddGoldLightning(aStartPos : TKMPointF);
      procedure AddWeatherParticle(aStartPos : TKMPointF; aClimate : TKMTerrainClimate);
      procedure AddDustParticle(aStartPos : TKMPointF);
      procedure AddUnitEffectParticle(aStartPos : TKMPointF; aEffect : TKMUnitEffectType);
      procedure AddFireParticle(aStartPos : TKMPointF);

      procedure Delete(aIndex : Integer);

      property Count : Integer read fCount;
      procedure UpdateState;
      procedure Paint(aTickLag : Single; aClipRect : TKMRect);
      procedure Save(SaveStream : TKMemoryStream);
      procedure Load(LoadStream : TKMemoryStream);
  end;

var gParticles : TKMParticlesCollection;

implementation
uses
  Math,
  KM_Game,
  KM_RenderPool,
  KM_Resource;
constructor TKMParticlesCollection.Create;
begin
  Inherited;
  fCount := 0;

  ParticlesAnims := [
                      Anim(0, 0, [1025]),//snow
                      Anim(0, 0, [818]),//rain
                      //white lightnings
                      Anim(0, 0, [1026]),//snow
                      Anim(0, 0, [1026]),//snow
                      Anim(0, 0, [1027]),//snow
                      Anim(0, 0, [1028]),//snow
                      Anim(0, 0, [1029]),//snow
                      Anim(0, 0, [1030]),//snow
                      //yellow lightnings
                      Anim(0, 0, [1032]),//snow
                      Anim(0, 0, [1033]),//snow
                      Anim(0, 0, [1034]),//snow
                      Anim(0, 0, [1035]),//snow
                      Anim(0, 0, [1036]),//snow
                      Anim(0, 0, [1037]),//snow
                      Anim(0, 0, [1752, 1753, 1754, 1755, 1756, 1757, 1758, 1759])//fire
                    ]
end;

procedure TKMParticlesCollection.Add(aStartPos: TKMPointF; aSpeed: TKMPointF; aLifeTime: Cardinal; aRX : TRXType; var aAnimation: TKMAnimation; aInFront: Boolean = False);
begin
  if not KMInRect(aStartPos, gGame.GamePlayInterface.Viewport.GetClip) then
    Exit;

  Inc(fCounter);
  if gGame.Weather.Settings.DecParticles > 0 then
    if fCounter mod (10 - gGame.Weather.Settings.DecParticles) = 0 then
      Exit;

  if fCount >= length(fParticles) then
    SetLength(fParticles, fCount + 16);

  with fParticles[fCount] do
  begin
    Pos  := aStartPos;
    Speed := aSpeed;
    LifeTime := aLifeTime;
    Age := 0;
    Animation := @aAnimation;
    Deleted := false;
    InFront := aInFront;
    RX := aRX
  end;
  Inc(fCount);
end;

procedure TKMParticlesCollection.AddSnow(aStartPos: TKMPointF);
begin
  Add(aStartPos, //startpos
      KMPointF(-0.025, 0.05), //speed/vector
      20, rxTrees, //lifeTime, rxType
      ParticlesAnims[0],
      true
    );
end;

procedure TKMParticlesCollection.AddRain(aStartPos: TKMPointF);
begin
  Add(aStartPos, //startpos
      KMPointF(-0.1, 0.2), //speed/vector
      10, rxTrees, //lifeTime, rxType
      ParticlesAnims[1],
      true
    );
end;

procedure TKMParticlesCollection.AddWhiteLightning(aStartPos: TKMPointF);
begin
  Add(aStartPos, //startpos
      KMPointF(0, 0), //speed/vector
      2, rxTrees, //lifeTime, rxType
      ParticlesAnims[2 + Random(6)],
      true
    );
end;

procedure TKMParticlesCollection.AddGoldLightning(aStartPos: TKMPointF);
begin
  Add(aStartPos, //startpos
      KMPointF(0, 0), //speed/vector
      2, rxTrees, //lifeTime, rxType
      ParticlesAnims[8 + Random(6)],
      true
    );
end;

procedure TKMParticlesCollection.AddWeatherParticle(aStartPos: TKMPointF; aClimate: TKMTerrainClimate);
begin
  case aClimate of
    tcNone,
    tcWarm1,
    tcWarm2,
    tcWet1,
    tcWet2,
    tcNeutral : AddRain(aStartPos);
    tcCold1,
    tcCold2 : AddSnow(aStartPos);
    tcDry1,
    tcDry2: ;

  end;
end;

procedure TKMParticlesCollection.AddDustParticle(aStartPos: TKMPointF);
const MAX_SPEED = 0.5;
var rSpeed : TKMPointF;
begin
  rSpeed.X := (Random(100) / 100 * MAX_SPEED) - MAX_SPEED / 2;
  rSpeed.Y := (Random(100) / 100 * MAX_SPEED) - MAX_SPEED / 2;
  Add(aStartPos, //startpos
      rSpeed, //speed/vector
      gRes.Units.BootsAnim.Count, rxUnits, //lifeTime, rxType
      gRes.Units.BootsAnim,
      true
    );
end;

procedure TKMParticlesCollection.AddUnitEffectParticle(aStartPos : TKMPointF; aEffect : TKMUnitEffectType);
const MAX_SPEED_X = 0.04;
var rSpeed : TKMPointF;
begin
  If aEffect = uetNone then
    Exit;
  rSpeed.X := (Random(100) / 100 * MAX_SPEED_X) - MAX_SPEED_X / 2;
  rSpeed.Y := -Random(100) / 100 / 20 - 0.02;
  aStartPos.X := aStartPos.X + 0.25 + (Random / 4);
  Add(aStartPos, //startpos
      rSpeed, //speed/vector
      15, rxGui, //lifeTime, rxType
      gRes.Units.EffectAnim[aEffect],
      true
    );
end;

procedure TKMParticlesCollection.AddFireParticle(aStartPos : TKMPointF);
const MAX_SPEED_X = 0.04;
var rSpeed : TKMPointF;
begin
  rSpeed.X := (Random(100) / 100 * MAX_SPEED_X) - MAX_SPEED_X / 2;
  rSpeed.Y := -Random(100) / 100 / 10 - 0.02;
  aStartPos.X := aStartPos.X + (Random * 0.2) - 0.1;
  Add(aStartPos, //startpos
      rSpeed, //speed/vector
      8, rxTrees, //lifeTime, rxType
      ParticlesAnims[14],
      true
    );
end;

procedure TKMParticlesCollection.Delete(aIndex: Integer);
begin
  if not InRange(aIndex, 0, fCount - 1) then
  Exit;

  {for I := aIndex to fCount - 2 do
    fParticles[I] := fParticles[I + 1];}
  fParticles[aIndex] := fParticles[fCount - 1];
  Dec(fCount);
end;

procedure TKMParticlesCollection.UpdateState;
var I : Integer;
begin
  for I := fCount - 1 downto 0 do
    with fParticles[I] do
    begin
      Inc(Age);
      if Age >= LifeTime then
      begin
        Deleted := true;
        Delete(I);
        Continue;
      end;
      Pos := KMPointFAdd(Pos, Speed);
    end;
end;

procedure TKMParticlesCollection.Paint(aTickLag : Single; aClipRect : TKMRect);
var I : Integer;
  force : Single;
begin
  KMRectGrow(aClipRect, -2);
  for I := 0 to fCount - 1 do
  with fParticles[I] do
    if not Deleted then
      if KMInRect(Pos, aClipRect) then
      begin
        gRenderPool.AddAnimation(Pos, Animation^, Age, 0, RX, false, false, 0, InFront);
        If InRange(Animation.Step[0],  1026, 1030) or InRange(Animation.Step[0],  1032, 1037) then
        begin
          force := (Age + aTickLag) / LifeTime;
          If force >= 0.5 then
            force := 0.5 - (force - 0.5);

          gRenderPool.AddLight(Pos.X, Pos.Y, 20, force * 0.5);
        end;
      end;
end;

procedure TKMParticlesCollection.Save(SaveStream: TKMemoryStream);
begin
  Exit; //do not save particles data, they are spawning too often and are deleted after short time
  SaveStream.PlaceMarker('Particles');
  SaveStream.Write(fCount);
  fParticles.Save(SaveStream);
end;

procedure TKMParticlesCollection.Load(LoadStream: TKMemoryStream);
begin
  Exit; //do not save particles data, they are spawning too often and are deleted after short time
  LoadStream.CheckMarker('Particles');
  LoadStream.Read(fCount);
  fParticles.Load(LoadStream);
end;


end.
