unit KM_UnitActionFight;
{$I KaM_Remake.inc}
interface
uses
  Classes, KM_CommonClasses, KM_Defaults, KM_CommonUtils, KromUtils, Math, SysUtils, KM_Units, KM_Points,
  KM_ResSound;


//Fight until we die or the opponent dies
type
  TKMUnitActionFight = class(TKMUnitAction)
  private
    fFightDelay: Integer; //Pause for this many ticks before going onto the next Step
    fOpponent: TKMUnit; //Who we are fighting with
    fVertexOccupied: TKMPoint; //The diagonal vertex we are currently occupying

    //Execute is broken up into multiple methods
      function ExecuteValidateOpponent(Step: Byte): TKMActionResult;
      function ExecuteProcessRanged(Step: Byte): Boolean;
      function ExecuteProcessMelee(Step: Byte): Boolean;

    function UpdateVertexUsage(const aFrom, aTo: TKMPoint): Boolean;
    procedure IncVertex(const aFrom, aTo: TKMPoint);
    procedure DecVertex;
    procedure MakeSound(IsHit: Boolean);
  public
    constructor Create(aUnit: TKMUnit; aActionType: TKMUnitActionType; aOpponent: TKMUnit);
    constructor Load(LoadStream: TKMemoryStream); override;
    destructor Destroy; override;
    function ActName: TKMUnitActionName; override;
    function CanBeInterrupted(aForced: Boolean = True): Boolean; override;
    function GetExplanation: UnicodeString; override;
    procedure SyncLoad; override;
    property GetOpponent: TKMUnit read fOpponent;
    function Execute: TKMActionResult; override;
    procedure Save(SaveStream: TKMemoryStream); override;
  end;

const
  MeleeSoundsHit: array [0..14] of TSoundFX = (
    sfxMelee34, sfxMelee35, sfxMelee36, sfxMelee41, sfxMelee42,
    sfxMelee44, sfxMelee45, sfxMelee46, sfxMelee47, sfxMelee48,
    sfxMelee49, sfxMelee50, sfxMelee55, sfxMelee56, sfxMelee57);

  MeleeSoundsMiss: array [0..8] of TSoundFX = (
    sfxMelee37, sfxMelee38, sfxMelee39,
    sfxMelee40, sfxMelee43, sfxMelee51,
    sfxMelee52, sfxMelee53, sfxMelee54);

implementation
uses
  KM_Entity,
  KM_HandsCollection, KM_HandTypes, KM_HandEntity,
  KM_Sound, KM_UnitWarrior, KM_Resource, KM_Projectiles, KM_ResTypes, KM_HandLogistics,
  KM_Terrain,
  KM_ResUnits, KM_Hand, KM_ScriptingEvents,
  KM_UnitGroup,
  KM_Particles;


const
  STRIKE_STEP = 5; //Melee units place hit on step 5



{ TUnitActionFight }
constructor TKMUnitActionFight.Create(aUnit: TKMUnit; aActionType: TKMUnitActionType; aOpponent: TKMUnit);
begin
  inherited Create(aUnit, aActionType, True);

  Assert(aUnit is TKMUnitWarrior, 'Can''t create fight action for not Warrior unit');

  fFightDelay     := -1;
  fOpponent       := aOpponent.GetPointer;
  If aUnit.UnitType <> utDefender then
    aUnit.Direction := KMGetDirection(fUnit.PositionF, fOpponent.PositionF); //Face the opponent from the beginning
  fVertexOccupied := KMPOINT_ZERO;
  if KMStepIsDiag(fUnit.Position, fOpponent.Position) and not TKMUnitWarrior(fUnit).IsRanged then
    if not (TKMUnitWarrior(fUnit).CanShootAndFight and (KMLengthDiag(fUnit.Position, fOpponent.Position) > 1.42)) then
      IncVertex(fUnit.Position, fOpponent.Position);
end;


destructor TKMUnitActionFight.Destroy;
begin
  gHands.CleanUpUnitPointer(fOpponent);
  if not KMSamePoint(fVertexOccupied, KMPOINT_ZERO) then
    DecVertex;

  inherited;
end;


constructor TKMUnitActionFight.Load(LoadStream: TKMemoryStream);
begin
  inherited;

  LoadStream.CheckMarker('UnitActionFight');
  LoadStream.Read(fOpponent, 4);
  LoadStream.Read(fFightDelay);
  LoadStream.Read(fVertexOccupied);
end;


procedure TKMUnitActionFight.SyncLoad;
begin
  inherited;

  fOpponent := gHands.GetUnitByUID(Integer(fOpponent));
end;


function TKMUnitActionFight.ActName: TKMUnitActionName;
begin
  Result := uanFight;
end;


function TKMUnitActionFight.GetExplanation: UnicodeString;
begin
  Result := 'Fighting';
end;


function TKMUnitActionFight.UpdateVertexUsage(const aFrom, aTo: TKMPoint): Boolean;
begin
  Result := True;
  if KMStepIsDiag(aFrom, aTo) then
  begin
    //If the new target has the same vertex as the old one, no change is needed
    if KMSamePoint(KMGetDiagVertex(aFrom, aTo), fVertexOccupied) then Exit;
    //Otherwise the new target's vertex is different to the old one, so remove old vertex usage and add new
    DecVertex;
    if fUnit.VertexUsageCompatible(aFrom, aTo) then
      IncVertex(aFrom, aTo)
    else
      Result := False; //This vertex is being used so we can't fight
  end
  else
    //The new target is not diagonal, make sure any old vertex usage is removed
    DecVertex;
end;


procedure TKMUnitActionFight.IncVertex(const aFrom, aTo: TKMPoint);
begin
  //Tell gTerrain that this vertex is being used so no other unit walks over the top of us
  Assert(KMSamePoint(fVertexOccupied, KMPOINT_ZERO), 'Fight vertex in use');

  fUnit.VertexAdd(aFrom, aTo);
  fVertexOccupied := KMGetDiagVertex(aFrom,aTo);
end;


procedure TKMUnitActionFight.DecVertex;
begin
  //Tell gTerrain that this vertex is not being used anymore
  if KMSamePoint(fVertexOccupied, KMPOINT_ZERO) then exit;

  fUnit.VertexRem(fVertexOccupied);
  fVertexOccupied := KMPOINT_ZERO;
end;


procedure TKMUnitActionFight.MakeSound(IsHit: Boolean);
var
  //Battlecry is the most noticable random sound, we would like to repeat it exactly the same in each replay (?)
  makeBattleCry: Boolean;
begin
  //Randomly make a battle cry. KaMRandom must always happen regardless of tile revelation
  makeBattleCry := KaMRandom(20, 'TKMUnitActionFight.MakeSound') = 0;

  //Do not play sounds if unit is invisible to gMySpectator
  //We should not use KaMRandom below this line because sound playback depends on FOW and is individual for each player
  if gMySpectator.FogOfWar.CheckTileRevelation(fUnit.Position.X, fUnit.Position.Y) < 255 then Exit;

  if makeBattleCry then
    gSoundPlayer.PlayWarrior(fUnit.UnitType, spBattleCry, fUnit.PositionF);

  case fUnit.UnitType of
    utGolem,
    utDefender,
    utBallista,
    utCatapult,
    utCrossbowman: gSoundPlayer.Play(sfxCrossbowDraw, fUnit.PositionF); // Aiming
    utArcher,
    utBowman:     gSoundPlayer.Play(sfxBowDraw,      fUnit.PositionF); // Aiming
    utRogue:  gSoundPlayer.Play(sfxSlingerShoot, fUnit.PositionF);
    else           begin
                     if IsHit then
                       gSoundPlayer.Play(MeleeSoundsHit[Random(Length(MeleeSoundsHit))], fUnit.PositionF)
                     else
                       gSoundPlayer.Play(MeleeSoundsMiss[Random(Length(MeleeSoundsMiss))], fUnit.PositionF);
                   end;
  end;
end;


function TKMUnitActionFight.ExecuteValidateOpponent(Step: Byte): TKMActionResult;
begin
  Result := arActContinues;
  //See if Opponent has walked away (i.e. Serf) or died
  if fOpponent.IsDeadOrDying //Don't continue to fight dead units
  or not fOpponent.Visible //Don't continue to fight units that have went into a house
  or (gHands[fUnit.Owner].Alliances[fOpponent.Owner] = atAlly) //Unit could become ally from script
  or not TKMUnitWarrior(fUnit).WithinFightRange(fOpponent.Position)
  or not fUnit.CanWalkDiagonally(fUnit.Position, fOpponent.Position)
  or ( (fUnit.UnitType = utPyro) and (fOpponent is TKMUnitWarriorMachine) and TKMUnitWarriorMachine(fOpponent).OnFire) then //Might be a tree between us now
  begin
    //After killing an opponent there is a very high chance that there is another enemy to be fought immediately
    //Try to start fighting that enemy by reusing this FightAction, rather than destroying it and making a new one
    Locked := False; //Fight can be interrupted by FindEnemy, otherwise it will always return nil!
    gHands.CleanUpUnitPointer(fOpponent); //We are finished with the old opponent
    fOpponent := TKMUnitWarrior(fUnit).FindEnemy(TKMUnitWarrior(fUnit).GetFightMinRange, TKMUnitWarrior(fUnit).GetFightMaxRange(true)); //Find a new opponent
    if fOpponent <> nil then
    begin
      //Start fighting this opponent by resetting the action
      fOpponent.GetPointer; //Add to pointer count
      TKMUnitWarrior(fUnit).OnPickedFight(TKMUnitWarrior(fUnit), fOpponent);
      Locked := True;
      fFightDelay := -1;
      //Ranged units should turn to face the new opponent immediately
      if TKMUnitWarrior(fUnit).IsRanged then
        If fUnit.UnitType <> utDefender then
          fUnit.Direction := KMGetDirection(fUnit.PositionF, fOpponent.PositionF)
        else
      else
        //Melee: If we haven't yet placed our strike, reset the animation step
        //Otherwise finish this strike then we can face the new opponent automatically
        if Step <= STRIKE_STEP then
          fUnit.AnimStep := 0; //Rest fight animation/sequence
    end
    else
    begin
      //No one else to fight, so we exit
      Result := arActDone;
    end;
  end;
end;


//A result of True means exit from Execute
function TKMUnitActionFight.ExecuteProcessRanged(Step: Byte): Boolean;
var
  W: TKMUnitWarrior;
  I : integer;
begin
  Result := False;

  W := TKMUnitWarrior(fUnit);
  // don't fire the arrow if unit has no ammo
  if (W.IsRanged or W.CanShootAndFight) and not ((W.BoltCount > 0) or W.InfinityAmmo) then
  begin
    Result := true;
    fFightDelay :=  W.AimingDelay;
    Exit;
  end;

  // Defender has a special animation before he can start walking
  If (W is TKMUnitWarriorDefender)
    and not TKMUnitWarriorDefender(W).CanAttack then
  begin
    Exit(true);
  end;

  if Step = 0 then
  begin
    if fFightDelay = -1 then //Initialize
      fFightDelay := W.AimingDelay;

    if fFightDelay > 0 then
    begin
      Dec(fFightDelay);
      Result := True; //do not increment AnimStep, just exit;
      Exit;
    end;
  end;

  //Slingshot sound should happen a bit later
  if Step = W.AimSoundDelay then
    MakeSound(False);
  
  if Step = W.FiringDelay then
  begin
    W.SetLastShootTime; //Record last time the warrior shot

    if fOpponent is TKMUnitWarriorSpy then
      TKMUnitWarriorSpy(fOpponent).SetAttackedTime;//Spy can only attack house

    If (W.UnitType = utCatapult) and gHands[W.Owner].ArmyDevUnlocked(33) then
    begin
      for I := 0 to 2 do
        If W.TakeBolt then
          gProjectiles.AimTarget(fUnit.PositionF, fOpponent, W.ProjectileType, fUnit, W.RangeMax, W.RangeMin);
    end else
      if W.TakeBolt then
        gProjectiles.AimTarget(fUnit.PositionF, fOpponent, W.ProjectileType, fUnit, W.RangeMax, W.RangeMin);

    fFightDelay := -1; //Reset
  end;
end;


//A result of True means exit from Execute
function TKMUnitActionFight.ExecuteProcessMelee(Step: Byte): Boolean;
  function HitUnit(aUnit : TKMUnit; var StopExec : Boolean) : Boolean;
  var
    isHit: Boolean;
    damage: Word;
  begin
    Result := true;
    if aUnit = nil then
      Exit(false);
    if aUnit.IsDeadOrDying then
      Exit(false);
    if aUnit.Owner = fUnit.Owner then
      Exit;
    If aUnit.IsAnimal then
      Exit;

    gScriptEvents.ProcUnitHit(aUnit, fUnit);
    aUnit.SetHitTime;//set hittime no matter if it does damage or not. He is in fight.

    if aUnit is TKMUnitWarriorSpy then
      TKMUnitWarriorSpy(aUnit).SetAttackedTime;//Spy can only attack house

    if fUnit.InstantKill then
    begin
      isHit := true;
      aUnit.HitPointsDecrease(aUnit.HitPointsMax, fUnit);
    end else
    if (fUnit.Attack > 300) then
    begin
      isHit := true;
      aUnit.HitPointsDecrease(TKMUnitWarrior(fUnit).DamageUnits, fUnit);
    end else
    begin
      //Base damage is the unit attack strength + AttackHorse if the enemy is mounted
      damage := fUnit.Attack;
      if (aUnit.UnitType in [low(UNIT_TO_GROUP_TYPE) .. high(UNIT_TO_GROUP_TYPE)]) and (UNIT_TO_GROUP_TYPE[aUnit.UnitType] = gtMounted) then
        damage := damage + fUnit.AttackHorse;
      if aUnit.UnitType <> utShieldBearer then
        damage := damage * (GetDirModifier(fUnit.Direction, aUnit.Direction) + 1); // Direction modifier
      If aUnit.UnitType in [utGolem, utGiant] then
        damage := damage + TKMUnitWarrior(fUnit).DamageHouse * 10;
      //Defence modifier
      //If (UNIT_TO_GROUP_TYPE[fUnit.UnitType] <> gtWreckers) and (aUnit.UnitType <> utPikeMachine) then
      If not TKMUnitWarrior(fUnit).CanIgnoreDefence(aUnit) then
        damage := damage div Math.max(aUnit.Defence, 1); //Not needed, but animals have 0 defence

      isHit := (aUnit.Defence <= 0) or (damage >= KaMRandom(101, 'TKMUnitActionFight.ExecuteProcessMelee')); //Damage is a % chance to hit
      if isHit then
        if TKMUnitWarrior(fUnit).DamageUnits > 0 then
          aUnit.HitPointsDecrease(TKMUnitWarrior(fUnit).DamageUnits, fUnit);
    end;
    MakeSound(isHit); //Different sounds for hit and for miss
    If IsHit and (aUnit is TKMUnitWarriorMachine) then
    begin
      If TKMUnitWarriorMachine(aUnit).DoThornsEffect then
      begin
        fUnit.HitPointsDecrease(90, 2, aUnit, false);
        StopExec := true;
      end;
    end;


  end;
var
  aLoc : TKMPointDir;
  doStop : Boolean;
begin
  doStop := false;
  if Step = 1 then
  begin
    //Tell the Opponent we are attacking him
    gHands[fOpponent.Owner].AI.UnitAttackNotification(fOpponent, TKMUnitWarrior(fUnit));

    //Tell our AI that we are in a battle and might need assistance! (only for melee battles against warriors)
    if (fOpponent is TKMUnitWarrior) and not TKMUnitWarrior(fUnit).IsRanged then
      gHands[fUnit.Owner].AI.UnitAttackNotification(fUnit, TKMUnitWarrior(fOpponent), False);
  end;

  //Melee units place hit on this step
  if {Step = STRIKE_STEP} ArrayContains(Step, gRes.Units[fUnit.UnitType].StrikeSteps) then
  begin
    If (fUnit.UnitType = utPyro) and (fOpponent.UnitType in SIEGE_MACHINES) then
      TKMUnitWarriorMachine(fOpponent).SetOnFire;

    If fUnit.UnitType in [utClubMan, utMaceFighter, utFlailFighter, utCrusher] then
      If TKMUnitGroup(TKMUnitWarrior(fUnit).Group).HasUnitType(utCrusher) then
      begin
        If fOpponent is TKMUnitWarrior then
        begin
          TKMUnitWarrior(fOpponent).BitinAdded := false;
          TKMUnitWarrior(fOpponent).Thought := thNone;
        end;
        case fUnit.UnitType of
          utClubMan : fOpponent.Attack := fOpponent.DefAttack - 1;
          utMaceFighter : fOpponent.Attack := fOpponent.DefAttack - 2;
          utFlailFighter : fOpponent.Attack := fOpponent.DefAttack - 5;
        end;
      end;



    HitUnit(fOpponent, doStop);
    If not doStop then
    begin
      If (fUnit.UnitType = utCrusher) and gHands[fUnit.Owner].ArmyDevUnlocked(42) then
      begin
        gHands.HitAllInRadius(fUnit, fOpponent, fOpponent.PositionF, 1.25, fUnit.Attack, 2, 50);
        gParticles.AddDustParticle(fOpponent.PositionF);
        gParticles.AddDustParticle(fOpponent.PositionF);
      end else
      If fUnit.UnitType = utGiant then
      begin
        gHands.HitAllInRadius(fUnit, fOpponent, fOpponent.PositionF, 1, 300, 4, 30);
        gParticles.AddDustParticle(fOpponent.PositionF);
        gParticles.AddDustParticle(fOpponent.PositionF);
      end else
      if fUnit.UnitType = utPikeMachine then
      begin
        aLoc := KMPointDir(fUnit.Position, fUnit.Direction);
        aLoc.Dir := DIR_TO_NEXT[aLoc.Dir];
        If not doStop then
          HitUnit(gTerrain.GetUnit(aLoc.DirFaceLoc), doStop);
        aLoc.Dir := DIR_TO_PREV2[aLoc.Dir];
        If not doStop then
          HitUnit(gTerrain.GetUnit(aLoc.DirFaceLoc), doStop);
      end else
      if fUnit.UnitType = utFlailFighter then
      begin
        aLoc := KMPointDir(fUnit.Position, fUnit.Direction);
        aLoc.Loc := aLoc.DirFaceLoc;
        aLoc.Loc := aLoc.DirFaceLoc;
        If not doStop then
          HitUnit(gTerrain.GetUnit(aLoc.Loc), doStop);
      end;
    end;
  end;
  Result := doStop;
  //In KaM melee units pause for 1 tick on Steps [0,3,6]. Made it random so troops are not striking in sync,
  //plus it adds randomness to battles
  if Step in [0,3,6] then
  begin
    if fFightDelay = -1 then //Initialize
      fFightDelay := KaMRandom(2, 'TKMUnitActionFight.ExecuteProcessMelee 2');

    if fFightDelay > 0 then
    begin
      dec(fFightDelay);
      Result := True; //Means exit from Execute
      Exit;
    end;

    fFightDelay := -1; //Reset
  end;
end;


function TKMUnitActionFight.Execute: TKMActionResult;
var
  cycle, step: Byte;
  W: TKMUnitWarrior;
  toDir : TKMDirection;
begin
  W := TKMUnitWarrior(fUnit);


  cycle := Max(gRes.Units[fUnit.UnitType].UnitAnim[ActionType, fUnit.Direction].Count, 1);
  step  := fUnit.AnimStep mod cycle;

  Result := ExecuteValidateOpponent(step);
  if Result = arActDone then
  begin
    // Face back to our order direction when we have done fighting with our enemy
    if W.IsRanged and (W.FaceDir <> dirNA) then
      fUnit.Direction := W.FaceDir;
    Exit;
  end;

  step := fUnit.AnimStep mod cycle; //Can be changed by ExecuteValidateOpponent, so recalculate it

  //Opponent can walk next to us, keep facing him
  if step = 0 then //Only change direction between strikes, otherwise it looks odd
  begin

    If fUnit.UnitType = utDefender then
    begin
      If TKMUnitWarriorDefender(fUnit).UnfoldsOrFolds then
        Exit;
      toDir := KMGetDirection(fUnit.PositionF, fOpponent.PositionF);
      //defender must correct his direction
      If (fUnit.Direction <> toDir) then
      begin
        if TKMUnitWarriorDefender(fUnit).Unfolded then
          TKMUnitWarriorDefender(fUnit).TryToFoldToUnfold
        else
        if TKMUnitWarriorDefender(fUnit).Folded then
        begin
          fUnit.Direction := ToDir;
          TKMUnitWarriorDefender(fUnit).TryToUnfold;
        end;
        Exit;
      end else
      if not TKMUnitWarriorDefender(fUnit).Unfolded then
      begin
        TKMUnitWarriorDefender(fUnit).TryToUnfold;
        Exit;
      end;

    end else
      fUnit.Direction := KMGetDirection(fUnit.PositionF, fOpponent.PositionF);
  end;

  //If the vertex usage has changed we should update it
  if not W.IsRanged then //Ranged units do not use verticies
    if not (TKMUnitWarrior(fUnit).CanShootAndFight and (KMLengthDiag(fUnit.Position, fOpponent.Position) > 1.42)) then
      if not UpdateVertexUsage(fUnit.Position, fOpponent.Position) then
      begin
        //The vertex is being used so we can't fight
        Result := arActDone;
        Exit;
      end;

  if W.IsRanged then
  begin
    if ExecuteProcessRanged(step) then
      Exit;
  end
  else
  if W.CanShootAndFight and (KMLengthDiag(W.Position, fOpponent.Position) > 4) then
  begin
    if ExecuteProcessRanged(step) then
      Exit;
  end else
  if ExecuteProcessMelee(step) then
    Exit;

  //Aiming Archers and pausing melee may miss a few ticks, (exited above) so don't put anything critical below!

  StepDone := (fUnit.AnimStep mod cycle = 0) or W.IsRanged or (W.CanShootAndFight and (KMLengthDiag(W.Position, fOpponent.Position) > 1.5)); //Archers may abandon at any time as they need to walk off imediantly
  Inc(fUnit.AnimStep);
end;


procedure TKMUnitActionFight.Save(SaveStream: TKMemoryStream);
begin
  inherited;

  SaveStream.PlaceMarker('UnitActionFight');
  if fOpponent <> nil then
    SaveStream.Write(fOpponent.UID) //Store ID, then substitute it with reference on SyncLoad
  else
    SaveStream.Write(Integer(0));
  SaveStream.Write(fFightDelay);
  SaveStream.Write(fVertexOccupied);
end;


function TKMUnitActionFight.CanBeInterrupted(aForced: Boolean = True): Boolean;
begin
  Result := (TKMUnitWarrior(fUnit).IsRanged and aForced) or not Locked; //Only allowed to interupt ranged fights
end;


end.
