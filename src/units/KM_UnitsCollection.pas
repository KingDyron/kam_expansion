unit KM_UnitsCollection;
{$I KaM_Remake.inc}
interface
uses
  Classes, Math, Types, Generics.Collections,
  KM_CommonClasses, KM_Defaults, KM_Points,
  KM_Terrain, KM_Units, KM_Houses;

//Memo on directives:
//Dynamic - declared and used (overriden) occasionally
//Virtual - declared and used (overriden) always
//Abstract - declared but must be overriden in child classes

type
  TKMUnitsCollection = class
  private
    fUnits: TKMList;
    fAmmoCarts: TList<TKMUnit>;
    function GetUnit(aIndex: Integer): TKMUnit; inline;
    function GetCount: Integer;
  public
    Feeders: TList<TKMUnit>;
    constructor Create;
    destructor Destroy; override;
    function AddUnit(aOwner: TKMHandID; aUnitType: TKMUnitType; const aLoc: TKMPointDir; aAutoPlace: Boolean = True;
                     aRequiredWalkConnect: Byte = 0; aInHouse: TKMHouse = nil): TKMUnit;
    procedure AddUnitToList(aUnit: TKMUnit);
    property Count: Integer read GetCount;
    property Units[aIndex: Integer]: TKMUnit read GetUnit; default; //Use instead of Items[.]
    procedure RemoveUnit(aUnit: TKMUnit);
    procedure RemoveAllUnits;
    procedure RemoveUnitsOutOfBounds(const aInsetRect: TKMRect);
    procedure DeleteUnitFromList(aUnit: TKMUnit);
    procedure OwnerUpdate(aOwner: TKMHandID);
    function HitTest(X, Y: Integer; const UT: TKMUnitType = utAny): TKMUnit;
    function GetUnitByUID(aUID: Integer): TKMUnit;
    function GetClosestUnit(const aPoint: TKMPoint; aTypes: TKMUnitTypeSet = [Low(TKMUnitType)..High(TKMUnitType)]): TKMUnit;
    procedure GetUnitsInRect(const aRect: TKMRect; List: TList<TKMUnit>);
    function GetTotalPointers: Integer;
    function ClosestAmmoCart(aLoc : TKMPoint; aAmmoType : TKMUnitAmmoType) : TKMUnit;
    procedure Clear;
    procedure Save(SaveStream: TKMemoryStream);
    procedure Load(LoadStream: TKMemoryStream);
    procedure SyncLoad;
    procedure UpdateState(aTick: Cardinal);
    procedure UpdateVisualState;
    procedure Paint(const aRect: TKMRect; aTickLag: Single);
  end;


implementation
uses
  SysUtils,
  KM_Entity,
  KM_Game, KM_GameParams, KM_HandsCollection, KM_Log, KM_Resource, KM_ResUnits, KM_UnitWarrior,
  KM_UnitActionWalkTo, KM_GameUIDTracker,
  KM_DevPerfLog, KM_DevPerfLogTypes,
  KM_CommonExceptions;


{ TKMUnitsCollection }
constructor TKMUnitsCollection.Create;
begin
  inherited Create;

  fUnits := TKMList.Create;
  Feeders := TList<TKMUnit>.Create;
  fAmmoCarts := TList<TKMUnit>.Create;
end;


destructor TKMUnitsCollection.Destroy;
begin
  //No need to free units individually since they are Freed by TKMList.Clear command in destructor
  FreeAndNil(fUnits);
  FreeAndNil(fAmmoCarts);
  FreeAndNil(Feeders);
  inherited;
end;


procedure TKMUnitsCollection.Clear;
begin
  fUnits.Clear;
  fAmmoCarts.Clear;
  Feeders.Clear;
end;


function TKMUnitsCollection.GetCount: Integer;
begin
  Result := fUnits.Count;
end;


function TKMUnitsCollection.GetUnit(aIndex: Integer): TKMUnit;
begin
  Result := fUnits[aIndex];
end;


//AutoPlace means we should try to find a spot for this unit instead of just placing it where we were told to
function TKMUnitsCollection.AddUnit(aOwner: TKMHandID; aUnitType: TKMUnitType; const aLoc: TKMPointDir;
                                    aAutoPlace: Boolean = True; aRequiredWalkConnect: Byte = 0; aInHouse: TKMHouse = nil): TKMUnit;
var
  uid: Integer;
  placeTo: TKMPoint;
  pointDir: TKMPointDir;
  U: TKMUnit;
begin
  if aAutoPlace then
  begin
    placeTo := KMPOINT_ZERO; // Will have 0:0 if no place found
    if aRequiredWalkConnect = 0 then
      aRequiredWalkConnect := gTerrain.GetWalkConnectID(aLoc.Loc);
    gHands.FindPlaceForUnit(aLoc.Loc.X, aLoc.Loc.Y, aUnitType, placeTo, aRequiredWalkConnect);
  end
  else
    placeTo := aLoc.Loc;

  //Check if Pos is within map coords first, as other checks rely on this
  if not gTerrain.TileInMapCoords(placeTo.X, placeTo.Y) then
  begin
    gLog.AddTime('Unable to add unit to ' + KM_Points.TypeToString(placeTo));
    Result := nil;
    Exit;
  end;

  if (aInHouse = nil) and gTerrain.HasUnit(placeTo) then
  begin
    U := TKMUnit(gTerrain.Land^[placeTo.Y,placeTo.X].IsUnit);
    raise ELocError.Create(Format('No space for %s at %s, tile is already occupied by %s, ID = %d',
                                  [gRes.Units[aUnitType].GUIName, aLoc.ToString, gRes.Units[U.UnitType].GUIName, U.UID]),
                           placeTo);
  end;

  pointDir := KMPointDir(placeTo, aLoc.Dir);
  uid := gUIDTracker.GetNewUID;
  case aUnitType of
    utMountedSerf:                Result := TKMUnitMountedSerf.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    utSerf:                       Result := TKMUnitSerf.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    utHouseBuilder,
    utBuilder:                    Result := TKMUnitWorker.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    utWoodcutter:                 Result := TKMUnitWoodcutter.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    utClayPicker,
    utMiner..utFisher,
    {utBuilder,}
    utStonemason..utMetallurgist: Result := TKMUnitCitizen.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    utFeeder:                     Result := TKMUnitFeeder.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    utOperator,
    utRecruit:                    Result := TKMUnitRecruit.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
    WARRIOR_MIN..WARRIOR_MAX:   If aUnitType in SIEGE_MACHINES then
                                begin
                                  case aUnitType of
                                    utSpikedTrap    : Result := TKMUnitWarriorSpikedTrap.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utAmmoCart   : Result := TKMUnitWarriorAmmoCart.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utMobileTower: Result := TKMUnitWarriorTower.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utRam        : Result := TKMUnitWarriorRam.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    else
                                      Result := TKMUnitWarriorMachine.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                  end;

                                end else
                                case aUnitType of
                                    utSpy        : Result := TKMUnitWarriorSpy.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utShip       : Result := TKMUnitWarriorShip.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utMedic      : Result := TKMUnitWarriorMedic.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utBattleShip : Result := TKMUnitWarriorBShip.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utBoat       : Result := TKMUnitWarriorBoat.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utLekter     : Result := TKMUnitWarriorLekter.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utPaladin    : Result := TKMUnitWarriorPaladin.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utChampion   : Result := TKMUnitWarriorChampion.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utTorchMan,
                                    utPyro        : Result := TKMUnitWarriorPyro.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utDefender    : Result := TKMUnitWarriorDefender.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utGuardian    : Result := TKMUnitWarriorGuardian.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    utCrusher    : Result := TKMUnitWarriorCrusher.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                    else Result := TKMUnitWarrior.Create(uid, aUnitType, pointDir, aOwner, aInHouse);
                                  end;
    // Do not specify aAddInHouse, we want to call TKMUnitAnimal constructor
    utWolf,
    utDeerMale..ANIMAL_MAX,
    utWatersnake..utDuck:         Result := TKMUnitAnimal.Create(uid, aUnitType, pointDir, aOwner);
    utFish:                       Result := TKMUnitFish.Create(uid, pointDir, aOwner);
  else
    raise ELocError.Create('Add ' + gRes.Units[aUnitType].GUIName, pointDir.Loc);
  end;

  if Result <> nil then
  begin
    fUnits.Add(Result);

    If gGame.Params.Tick > 0 then
      If Result.Owner >= 0 then
      if gHands[Result.Owner].EconomyDevUnlocked(10) then
        Result.ConditionPace := Result.ConditionPace + 1;

    if not gGameParams.IsMapEditor then
    begin
      if aUnitType = utAmmoCart then
        fAmmoCarts.Add(Result)
      else
      if aUnitType = utFeeder then
        Feeders.Add(Result);
    end;
  end;
end;


procedure TKMUnitsCollection.AddUnitToList(aUnit: TKMUnit);
begin
  Assert(gGameParams.IsMapEditor); // Allow to add existing Unit directly only in MapEd
  if aUnit <> nil then
    fUnits.Add(aUnit);
end;


procedure TKMUnitsCollection.RemoveUnit(aUnit: TKMUnit);
begin
  aUnit.CloseUnit; //Should free up the unit properly (freeing terrain usage and memory)
  fUnits.Remove(aUnit); //Will free the unit

  if fAmmoCarts.IndexOf(aUnit) >= 0 then
    fAmmoCarts.Remove(aUnit);
end;


procedure TKMUnitsCollection.RemoveUnitsOutOfBounds(const aInsetRect: TKMRect);
var
  I: Integer;
  newMapRect: TKMRect;
begin
  Assert(gGameParams.IsMapEditor);
  if Count <= 0 then Exit;

  newMapRect := KMRectGrow(gTerrain.MapRect, aInsetRect);

  for I := 0 to Count - 1 do
    if not KMInRect(Units[I].Position, newMapRect) then
      Units[I].CloseUnit;
end;


procedure TKMUnitsCollection.RemoveAllUnits;
var
  I: Integer;
begin
  if Count <= 0 then Exit;

  for I := 0 to Count - 1 do
    Units[I].CloseUnit;

  fUnits.Clear;
  fAmmoCarts.Clear;
end;


procedure TKMUnitsCollection.DeleteUnitFromList(aUnit: TKMUnit);
begin
  Assert(gGameParams.IsMapEditor); // Allow to delete existing Unit directly only in MapEd
  if (aUnit <> nil) then
    fUnits.Extract(aUnit);  // use Extract instead of Delete, cause Delete nils inner objects somehow
end;


procedure TKMUnitsCollection.OwnerUpdate(aOwner: TKMHandID);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    Units[I].Owner := aOwner;
end;


function TKMUnitsCollection.HitTest(X, Y: Integer; const UT: TKMUnitType = utAny): TKMUnit;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
    if Units[I].HitTest(X,Y,UT) and not Units[I].IsDead then
    begin
      Result := Units[I];
      Exit;
    end;
end;


function TKMUnitsCollection.GetUnitByUID(aUID: Integer): TKMUnit;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to Count - 1 do
    if aUID = Units[I].UID then
    begin
      Result := Units[I];
      exit;
    end;
end;


procedure TKMUnitsCollection.GetUnitsInRect(const aRect: TKMRect; List: TList<TKMUnit>);
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    if KMInRect(Units[I].PositionF, aRect) and not Units[I].IsDeadOrDying then
      List.Add(Units[I]);
end;


function TKMUnitsCollection.GetClosestUnit(const aPoint: TKMPoint; aTypes: TKMUnitTypeSet = [Low(TKMUnitType)..High(TKMUnitType)]): TKMUnit;
var
  I: Integer;
  bestDist, dist: Single;
begin
  Result := nil;
  bestDist := MaxSingle; //Any distance will be closer than that
  for I := 0 to Count - 1 do
    if not Units[I].IsDeadOrDying and Units[I].Visible and (Units[I].UnitType in aTypes) then
    begin
      dist := KMLengthSqr(Units[I].Position, aPoint);
      if dist < bestDist then
      begin
        bestDist := dist;
        Result := Units[I];
      end;
    end;
end;


function TKMUnitsCollection.GetTotalPointers: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Count - 1 do
    Inc(Result, Units[I].PointerCount);
end;

function  TKMUnitsCollection.ClosestAmmoCart(aLoc : TKMPoint; aAmmoType : TKMUnitAmmoType) : TKMUnit;
var U : TKMUnit;
  lastCount : Word;
  I : Integer;
begin
  Result := nil;
  lastCount := 0;

  if fAmmoCarts.Count = 0 then
    Exit;

  for I := 0 to fAmmoCarts.Count - 1 do
  begin
    U := fAmmoCarts[I];
    if (U = nil) or (U.IsDeadOrDying) then
      Continue;

    if KMLengthDiag(U.Position, aLoc) <= 8 then
      if TKMUnitWarriorAmmoCart(U).Ammo[aAmmoType] > lastCount then
      begin
        Result := U;
        lastCount := TKMUnitWarriorAmmoCart(U).Ammo[aAmmoType];
      end;
      
    
  end;

end;

procedure TKMUnitsCollection.Save(SaveStream: TKMemoryStream);
var
  I: Integer;
begin
  SaveStream.PlaceMarker('Units');
  SaveStream.Write(Count);
  for I := 0 to Count - 1 do
  begin
    //We save unit type to know which unit class to load
    SaveStream.Write(Units[I].UnitType, SizeOf(Units[I].UnitType));
    Units[I].Save(SaveStream);
  end;
end;


procedure TKMUnitsCollection.Load(LoadStream: TKMemoryStream);
var
  I, newCount: Integer;
  unitType: TKMUnitType;
  U: TKMUnit;
begin
  LoadStream.CheckMarker('Units');
  LoadStream.Read(newCount);
  for I := 0 to newCount - 1 do
  begin
    LoadStream.Read(unitType, SizeOf(unitType));
    case unitType of
      utMountedSerf:            U := TKMUnitMountedSerf.Load(LoadStream);
      utSerf:                   U := TKMUnitSerf.Load(LoadStream);
      utHouseBuilder,
      utBuilder:                U := TKMUnitWorker.Load(LoadStream);
      utWoodCutter:             U := TKMUnitWoodcutter.Load(LoadStream);
      utMiner..utFisher,
      {utWorker,}
      utClayPicker,
      utStonemason..utMetallurgist:
                                U := TKMUnitCitizen.Load(LoadStream);
      utOperator,
      utRecruit:                U := TKMUnitRecruit.Load(LoadStream);
      utFeeder:                 U := TKMUnitFeeder.Load(LoadStream);
      WARRIOR_MIN..WARRIOR_MAX: If unitType in SIEGE_MACHINES then
                                begin
                                  case unitType of
                                    utSpikedTrap    : U := TKMUnitWarriorSpikedTrap.Load(LoadStream);
                                    utMobileTower   : U := TKMUnitWarriorTower.Load(LoadStream);
                                    utRam           : U := TKMUnitWarriorRam.Load(LoadStream);
                                    utAmmoCart      : U := TKMUnitWarriorAmmoCart.Load(LoadStream);
                                    else
                                      U := TKMUnitWarriorMachine.Load(LoadStream);
                                  end;

                                end else
                                case unitType of
                                  utSpy           : U := TKMUnitWarriorSpy.Load(LoadStream);
                                  utShip          : U := TKMUnitWarriorShip.Load(LoadStream);
                                  utMedic         : U := TKMUnitWarriorMedic.Load(LoadStream);
                                  utBattleShip    : U := TKMUnitWarriorBShip.Load(LoadStream);
                                  utBoat          : U := TKMUnitWarriorBoat.Load(LoadStream);
                                  utLekter        : U := TKMUnitWarriorLekter.Load(LoadStream);
                                  utPaladin       : U := TKMUnitWarriorPaladin.Load(LoadStream);
                                  utChampion      : U := TKMUnitWarriorChampion.Load(LoadStream);
                                  utTorchMan,
                                  utPyro          : U := TKMUnitWarriorPyro.Load(LoadStream);
                                  utDefender      : U := TKMUnitWarriorDefender.Load(LoadStream);
                                  utGuardian      : U := TKMUnitWarriorGuardian.Load(LoadStream);
                                  utCrusher      : U := TKMUnitWarriorCrusher.Load(LoadStream);
                                  else U := TKMUnitWarrior.Load(LoadStream);
                                end;
      utWolf,
      utDeerMale..ANIMAL_MAX,
      utWatersnake..utDuck:     U := TKMUnitAnimal.Load(LoadStream);
      utFish:                     U := TKMUnitFish.Load(LoadStream);
    else
      U := nil;
    end;

    if U <> nil then
    begin
      fUnits.Add(U);
      if unitType = utAmmoCart then
        fAmmoCarts.Add(U)
      else
      if unitType = utFeeder then
        Feeders.Add(U);
    end
    else
      gLog.AddAssert('Unknown unit type in Savegame');
  end;
end;


procedure TKMUnitsCollection.SyncLoad;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    Units[I].SyncLoad;
end;


procedure TKMUnitsCollection.UpdateVisualState;
var
  I: Integer;
begin
  Assert(gGameParams.IsMapEditor);

  for I := Count - 1 downto 0 do
    if not Units[I].IsDead then
      Units[I].UpdateVisualState;
end;


procedure TKMUnitsCollection.UpdateState(aTick: Cardinal);
var
  I: Integer;
begin
  {$IFDEF PERFLOG}
  gPerfLogs.SectionEnter(psUnits);
  {$ENDIF}
  try
    for I := Count - 1 downto 0 do
      if not Units[I].IsDead then
      begin
        Units[I].UpdateState;
        Units[I].UpdateVisualState;
      end
      else
        if FREE_POINTERS and (Units[I].PointerCount = 0) then
          fUnits.Delete(I);
  finally
    {$IFDEF PERFLOG}
    gPerfLogs.SectionLeave(psUnits);
    {$ENDIF}
  end;
    //   --     POINTER FREEING SYSTEM - DESCRIPTION     --   //
    //  This system was implemented because unit and house objects cannot be freed until all pointers
    //  to them (in tasks, delivery queue, etc.) have been freed, otherwise we have pointer integrity
    //  issues.

    //   --     ROUGH OUTLINE     --   //
    // - Units and houses have fPointerCount, which is the number of pointers to them. (e.g. tasks,
    //   deliveries) This is kept up to date by the thing that is using the pointer. On create it uses
    //   GetPointer to get the pointer and increase the pointer count and on destroy it decreases
    //   it with ReleasePointer.
    // - When a unit dies, the object is not destroyed. Instead a flag (boolean) is set to say that we
    //   want to destroy but can't because there still might be pointers to the unit. From then on
    //   every update state it checks to see if the pointer count is 0 yet. If it is then the unit is
    //   destroyed.
    // - For each place that contains a pointer, it should check everytime the pointer is used to see
    //   if it has been destroy. If it has then we free the pointer and reduce the count.
    //   (and do any other action nececary due to the unit/house dying)
end;


procedure TKMUnitsCollection.Paint(const aRect: TKMRect; aTickLag: Single);
const
  MARGIN = 2;
var
  I: Integer;
  growRect: TKMRect;
begin
  //Add additional margin to compensate for units height
  growRect := KMRectGrow(aRect, MARGIN);

  for I := 0 to Count - 1 do
  if (Units[I] <> nil)
    and not Units[I].IsDead
    and ((SHOW_UNIT_ROUTES
          and (Units[I].Action is TKMUnitActionWalkTo)
          and TKMUnitActionWalkTo(Units[I].Action).NeedToPaint(growRect))
        or KMInRect(Units[I].PositionF, growRect)) then
    Units[I].Paint(aTickLag);
end;


end.
