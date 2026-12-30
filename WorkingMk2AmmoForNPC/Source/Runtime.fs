namespace WorkingMk2AmmoForNPC.Source

open System
open System.Collections.Generic
open System.Numerics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type internal Mk2Runtime(
    game: GameAccess,
    configuration: Mk2EffectiveConfiguration,
    lowLevelEvents: ILowLevelEventStream,
    timeline: IShotTimeline) =
    do ArgumentNullException.ThrowIfNull(game)
    do ArgumentNullException.ThrowIfNull(lowLevelEvents)
    do ArgumentNullException.ThrowIfNull(timeline)

    let subscriptionCapacity = 2048
    let maximumEventsPerTick = 128
    let shotLifetime = TimeSpan.FromMilliseconds 1250.0
    let explosionEffect = "WorkingMk2AmmoForNPC.Explosion"
    let impactEffect = "WorkingMk2AmmoForNPC.Impact"
    let damageEffect = "WorkingMk2AmmoForNPC.Damage"
    let shooterStateLifetime = TimeSpan.FromSeconds 30.0
    let shotgunFallbackWindow = TimeSpan.FromMilliseconds 150.0
    let depthOfSurface = 0.1f
    let stepBeforeImpact = 0.3f
    let farthestGunFromSource = 3.0f
    let ownBulletReach = 0.6f
    let ownBulletTime = TimeSpan.FromMilliseconds 300.0
    let vehicleDepth = 1.5f
    let reachWithoutRange = 100.0f
    let vehicleHealthWhenNew = 1000.0f
    let smallestVehicleLoss = 0.5f
    let vehicleReadingLifetime = TimeSpan.FromSeconds 2.0
    let blastArrives = TimeSpan.FromMilliseconds 250.0

    let updates = new LowLevelEventDemand<ShotUpdate>(timeline.SubscribeShots(subscriptionCapacity))
    let effects = Mk2Effects(game)
    let shooterStates = Dictionary<int, ShooterRuntimeState>()
    let victimStates = Dictionary<int, VictimRuntimeState>()
    let shots = Dictionary<Shot, ShotContext>(HashIdentity.Reference)
    let resolvedRuleCache = Dictionary<struct (int * uint32), ComponentRule>()
    let shotgunFallback = Dictionary<struct (int * int * uint32), TimeSpan>()
    let shotKeysToRemove = ResizeArray<Shot>()
    let shooterHandlesToRemove = ResizeArray<int>()
    let victimHandlesToRemove = ResizeArray<int>()
    let vehicleStates = Dictionary<int, VehicleRuntimeState>()
    let vehicleHandlesToRemove = ResizeArray<int>()
    let blasts = ResizeArray<PendingBlast>()
    let ownBullets = ResizeArray<struct (int * TimeSpan * Vector3)>()
    let declared = DeclaredAmmo(configuration.Steps)
    let explosives = declared.Explosive |> List.map (fun struct (weapon, ammo) -> game.DeclareExplosive(weapon, ammo))
    let ammunition = Mk2Catalog.all @ declared.All
    let findSteps ammo moment = configuration.Steps |> Array.filter (fun step -> step.Ammo = ammo && step.Moment = moment)
    let stepsByMoment =
        [ for ammo in ammunition do
              for moment in Mk2Catalog.moments do
                  struct (ammo, moment), findSteps ammo moment ]
        |> dict
        |> Dictionary
    let stepsDecidedWhenFired =
        ammunition
        |> List.map (fun ammo -> ammo, configuration.Steps |> Array.filter (fun step -> step.Ammo = ammo && step.IsDecidedWhenFired))
        |> Map
    let getSteps (rule: ComponentRule) moment = stepsByMoment[struct (rule.Effect, moment)]
    let burnSeconds (rule: ComponentRule) =
        getSteps rule Moment.DiedOnFire
        |> Array.tryPick (fun step -> step.Actions |> List.tryPick (function StepAction.BurnBody seconds -> Some seconds | _ -> None))
    let isForWeapon weapon (step: FormulaStep) = step.Weapons.IsEmpty || step.Weapons.Contains(weapon)
    let resolvedRuleKeysToRemove = ResizeArray<struct (int * uint32)>()
    let shotgunKeysToRemove = ResizeArray<struct (int * int * uint32)>()

    let mutable dropped = updates.DroppedCount
    let mutable disposed = false
    let mutable aimAcceptedCount = 0UL
    let mutable victimLastKnownCreatedCount = 0UL
    let mutable victimLastKnownReusedCount = 0UL
    let mutable victimLastKnownRefreshedCount = 0UL
    let mutable nextMaintenanceAt = TimeSpan.Zero
    let mutable victimDeltaObservedCount = 0UL
    let mutable damageReceivedCount = 0UL
    let mutable victimRejectedCount = 0UL
    let mutable ruleMatchedCount = 0UL
    let mutable shotMatchedCount = 0UL
    let mutable shotNotMatchedCount = 0UL
    let mutable magnitudeAvailableCount = 0UL
    let mutable magnitudeUnavailableCount = 0UL
    let mutable settlementAttemptedCount = 0UL
    let mutable settlementAppliedCount = 0UL
    let mutable settlementNoChangeCount = 0UL
    let mutable penetratedCount = 0UL
    let mutable weakPointCount = 0UL
    let mutable vehiclesDamagedCount = 0UL
    let mutable blastedCount = 0UL
    let mutable firesSpreadCount = 0UL
    let mutable activityCount = 0UL
    let mutable lastStage = "Initialized"
    let mutable lastCulpritHandle = 0
    let mutable lastVictimHandle = 0
    let mutable lastWeaponHash = 0u
    let mutable lastComponentHash = 0u
    let mutable lastComponentName = String.Empty
    let mutable lastEffect = String.Empty
    let mutable lastBeforeHealth = 0
    let mutable lastBeforeArmour = 0
    let mutable lastAfterHealth = 0
    let mutable lastAfterArmour = 0
    let mutable lastObservedDamage = 0
    let mutable lastBaseDamage = 0f
    let mutable lastMagnitudeSource = DamageMagnitudeSource.Unavailable

    let observeDamage (event: ShotUpdate) stage =
        lastStage <- stage
        lastCulpritHandle <- event.ShooterHandle
        lastVictimHandle <- event.VictimHandle
        lastWeaponHash <- event.WeaponHash
        lastComponentHash <- 0u
        lastComponentName <- String.Empty
        lastEffect <- String.Empty
        lastBaseDamage <- event.BaseDamage
        lastMagnitudeSource <- event.MagnitudeSource

    let observeRule (rule: ComponentRule) =
        lastComponentHash <- rule.ComponentHash
        lastComponentName <- rule.ComponentName
        lastEffect <- rule.Effect.ToString()

    let observeStage stage =
        lastStage <- stage
        activityCount <- activityCount + 1UL

    let isPumpShotgunRule (rule: ComponentRule) =
        rule.ComponentName.StartsWith(
            "COMPONENT_PUMPSHOTGUN_MK2_",
            StringComparison.Ordinal)

    let discardBufferedInput () =
        let mutable update = Unchecked.defaultof<ShotUpdate>
        let mutable remaining = subscriptionCapacity
        while remaining > 0 && updates.TryRead(&update) do
            remaining <- remaining - 1
        shots.Clear()
        resolvedRuleCache.Clear()
        shotgunFallback.Clear()
        dropped <- updates.DroppedCount
    let continuityBroken () = updates.DroppedCount <> dropped

    let tryGetShooterState (ped: Ped) now =
        match shooterStates.TryGetValue(ped.Value) with
        | true, state ->
            state.LastSeenAt <- now
            Some state
        | _ ->
            if not (game.IsNpcShooter(ped)) then
                None
            else
                let state = ShooterRuntimeState(ped, now)
                shooterStates.Add(ped.Value, state)
                Some state

    let isKnownWeapon weaponHash = Option.isSome (RuleCatalog.tryGetCandidates weaponHash) || declared.Has weaponHash

    let tryResolveMk2Rule (shooter: Ped) weaponHash =
        let key = struct (shooter.Value, weaponHash)
        match resolvedRuleCache.TryGetValue(key) with
        | true, rule when game.IsComponentActive(shooter, weaponHash, rule.ComponentHash) -> Some rule
        | _ ->
            match RuleCatalog.tryGetCandidates weaponHash with
            | None -> None
            | Some candidates ->
                let mutable active : ComponentRule option = None
                let mutable equipped : ComponentRule option = None
                let mutable activeCount = 0
                let mutable equippedCount = 0
                for candidate in candidates do
                    if game.HasComponent(shooter, weaponHash, candidate.ComponentHash) then
                        equipped <- Some candidate
                        equippedCount <- equippedCount + 1
                        if game.IsComponentActive(shooter, weaponHash, candidate.ComponentHash) then
                            active <- Some candidate
                            activeCount <- activeCount + 1
                let resolved =
                    if activeCount = 1 then active
                    elif activeCount = 0 && equippedCount = 1 then equipped
                    else None
                match resolved with
                | Some rule -> resolvedRuleCache[key] <- rule
                | None -> resolvedRuleCache.Remove(key) |> ignore
                resolved

    let tryResolveRule (shooter: Ped) weaponHash =
        match tryResolveMk2Rule shooter weaponHash with
        | Some rule -> Some rule
        | None -> declared.TryResolve(weaponHash, fun () -> game.GetAmmoType(shooter, weaponHash))

    let createVictimLastKnown victimAddress (victim: Ped) =
        let snapshot = game.ReadPedVitals(victim)
        let state = VictimRuntimeState(victimAddress, victim, snapshot)
        victimStates[victim.Value] <- state
        victimLastKnownCreatedCount <- victimLastKnownCreatedCount + 1UL
        state

    let ensureVictimLastKnown victimAddress (victim: Ped) =
        match victimStates.TryGetValue(victim.Value) with
        | true, state when
            state.VictimAddress = 0UL ||
            victimAddress = 0UL ||
            state.VictimAddress = victimAddress ->
            if state.VictimAddress = 0UL && victimAddress <> 0UL then
                state.VictimAddress <- victimAddress
            let snapshot = game.ReadPedVitals(victim)
            let lastKnown = state.LastKnown
            let advanced =
                snapshot.Health >= lastKnown.Health &&
                snapshot.Armour >= lastKnown.Armour &&
                (snapshot.Health > lastKnown.Health ||
                 snapshot.Armour > lastKnown.Armour)
            if advanced then
                state.LastKnown <- snapshot
                victimLastKnownRefreshedCount <-
                    victimLastKnownRefreshedCount + 1UL
            else
                victimLastKnownReusedCount <- victimLastKnownReusedCount + 1UL
            state
        | true, _ ->
            createVictimLastKnown victimAddress victim
        | _ ->
            createVictimLastKnown victimAddress victim

    let tryFindOpponent (shooter: Ped) (shot: Shot) =
        let victim = Ped(shot.TargetHandle)
        if victim.Value <> 0 && game.IsValidPed(victim) then Some victim else game.TryFindOpponent(shooter)

    let processAim (event: ShotUpdate) =
        let shooter = Ped(event.ShooterHandle)
        if game.IsNpcShooter(shooter) then
            let weapon = game.GetSelectedWeapon(shooter)
            if isKnownWeapon weapon && Option.isSome (tryResolveRule shooter weapon) then
                for struct (handle, address) in
                    [| struct (event.ShooterHandle, event.ShooterAddress); struct (event.VictimHandle, event.VictimAddress) |] do
                    let person = Ped(handle)
                    if handle <> 0 && game.IsValidPed(person) && game.IsHuman(person) then
                        ensureVictimLastKnown address person |> ignore
                aimAcceptedCount <- aimAcceptedCount + 1UL
                lastCulpritHandle <- event.ShooterHandle
                lastVictimHandle <- event.VictimHandle
                observeStage "AimAccepted"

    let tryFindShot (shot: Shot | null) =
        match shot with
        | null -> None
        | known ->
            match shots.TryGetValue(known) with
            | true, value -> Some value
            | _ -> None

    let isChosen (shot: ShotContext) (shooterState: ShooterRuntimeState) (step: FormulaStep) =
        isForWeapon shot.Shot.Fired.WeaponHash step &&
        (if step.IsDecidedWhenFired then shot.Passed.Contains(step.Index) else shooterState.Effects.DecideNow(step))

    let tryGetDamage (shot: ShotContext) =
        let weapon = shot.Shot.Fired.WeaponHash
        match game.TryGetWeaponDamage(weapon, shot.Rule.ComponentHash) with
        | Some value -> Some value
        | None -> game.TryGetWeaponDamage(weapon, 0u)

    let findPeopleBlastedThroughCover (shot: ShotContext) (position: Vector3) =
        let blasts =
            match shooterStates.TryGetValue(shot.Shooter.Value) with
            | true, shooterState ->
                [ for step in getSteps shot.Rule Moment.HitAnything do
                      let found = step.Actions |> List.choose (function StepAction.BlastThrough(radius, share) -> Some struct (radius, share) | _ -> None)
                      if not found.IsEmpty && isChosen shot shooterState step then yield! found ]
            | _ -> []
        match blasts, tryGetDamage shot with
        | [], _
        | _, None -> []
        | _, Some damage ->
            let back = game.GetChestPosition(shot.Shooter) - position
            let start = if back.LengthSquared() > 0.01f then position + Vector3.Normalize(back) * stepBeforeImpact else position
            [ for struct (radius, share) in blasts do
                  for person in game.FindPeopleNear(shot.Shooter, position, radius) do
                      let chest = game.GetChestPosition(person)
                      let isHidden (place: Vector3) = game.IsPathBlocked(start, place, true)
                      if isHidden chest && (game.TryGetHeadPosition(person) |> Option.forall isHidden) then
                          { Person = person
                            Before = game.ReadPedVitals(person)
                            Damage = damage * share * (1.0f - Vector3.Distance(chest, position) / radius) } ]

    let applyExplosionAt (shot: ShotContext) explosionType position now =
        if shot.Shot.TryClaim(explosionEffect) then
            let people = findPeopleBlastedThroughCover shot position
            game.AddOwnedExplosion(
                shot.Shooter,
                position,
                explosionType)
            if not people.IsEmpty then blasts.Add { DueAt = now + blastArrives; People = people }

    let blastThroughCover now =
        for blast in blasts do
            if now >= blast.DueAt then
                for target in blast.People do
                    if game.IsValidPed(target.Person) && not (game.IsDead(target.Person)) && game.CanReceiveSyntheticDamage(target.Person) then
                        let vitals = game.ReadPedVitals(target.Person)
                        let isUnhurt = vitals.Health >= target.Before.Health && vitals.Armour >= target.Before.Armour
                        if isUnhurt && effects.Blast(target.Person, target.Damage) then
                            blastedCount <- blastedCount + 1UL
                            victimStates.Remove(target.Person.Value) |> ignore
                            observeStage "BlastedThroughCover"
        blasts.RemoveAll(fun blast -> now >= blast.DueAt) |> ignore

    let resolveExplosionPosition (shot: ShotContext) victim =
        match Option.ofNullable shot.Shot.ImpactPosition with
        | Some position -> position
        | None ->
            match game.TryGetLastImpact(shot.Shooter) with
            | Some position -> position
            | None -> game.GetPosition(victim)

    let tryGetBulletLine (shooter: Ped) (source: Vector3) (impact: Vector3) =
        match game.TryGetGunPosition(shooter) with
        | None -> None
        | Some gun ->
            let isKnown = source <> Vector3.Zero && Single.IsFinite(source.LengthSquared())
            if isKnown && Vector3.Distance(source, gun) > farthestGunFromSource then None
            else
                let path = impact - (if isKnown then source else gun)
                if path.LengthSquared() > 0.01f then Some(struct (Vector3.Normalize(path), path.Length())) else None

    let isOwnBullet (shooter: Ped) (impact: Vector3) now =
        ownBullets.RemoveAll(fun struct (_, at, _) -> now - at > ownBulletTime) |> ignore
        ownBullets.Exists(fun struct (handle, _, position) ->
            handle = shooter.Value && Vector3.Distance(position, impact) <= ownBulletReach)

    let depthOf (impact: Vector3) (direction: Vector3) (position: Vector3) = Vector3.Dot(position - impact, direction)

    let missDistance impact direction position =
        Vector3.Distance(position, impact + direction * depthOf impact direction position)

    let isPassed radius impact direction (person: Ped) =
        let isNear position =
            depthOf impact direction position > 0.0f &&
            missDistance impact direction position <= radius
        isNear (game.GetChestPosition(person)) || game.TryGetHeadPosition(person) |> Option.exists isNear

    let findPeopleBehind radius (shot: ShotContext) (impact: Vector3) (direction: Vector3) (travelled: single) =
        let reach = (game.TryGetWeaponRange(shot.Shooter) |> Option.defaultValue reachWithoutRange) - travelled
        let found = Dictionary<int, Vector3>()
        if reach > depthOfSurface then
            let bodies = game.FindBodiesOnPath(impact - direction * stepBeforeImpact, impact + direction * reach)
            let hitDirectly =
                bodies
                |> Seq.filter (fun body -> body.Person.Value <> 0 && depthOf impact direction body.Position <= depthOfSurface)
                |> Seq.map _.Person.Value
                |> HashSet
            let add (person: Ped) position =
                if person.Value <> shot.Shooter.Value &&
                   not (hitDirectly.Contains(person.Value)) &&
                   game.IsValidPed(person) &&
                   not (game.IsDead(person)) then
                    found.TryAdd(person.Value, position) |> ignore
            let addIfPassed (person: Ped) =
                if person.Value <> 0 && game.IsValidPed(person) && isPassed radius impact direction person then
                    add person (game.GetChestPosition(person))
            for body in bodies do
                if body.Person.Value <> 0 then add body.Person body.Position
                else
                    for occupant in game.GetOccupants(body.Vehicle) do addIfPassed occupant
            let target = Ped(shot.Shot.TargetHandle)
            if target.Value <> 0 && game.IsValidPed(target) &&
               depthOf impact direction (game.GetChestPosition(target)) <= reach then
                addIfPassed target
        found

    let penetrate radius share (fadeOver: single voption) stopsAtWalls (shot: ShotContext) source impact now =
        match tryGetBulletLine shot.Shooter source impact with
        | Some struct (direction, travelled) when not (isOwnBullet shot.Shooter impact now) ->
            let weapon = shot.Shot.Fired.WeaponHash
            match tryGetDamage shot with
            | None -> ()
            | Some value ->
                for KeyValue(handle, position) in findPeopleBehind radius shot impact direction travelled do
                    let left =
                        match fadeOver with
                        | ValueSome distance -> 1.0f - max 0.0f (depthOf impact direction position) / distance
                        | ValueNone -> 1.0f
                    let isStopped = stopsAtWalls && game.IsPathBlocked(impact + direction * depthOfSurface, position, false)
                    if left > 0.0f && not isStopped && shot.PeopleReached.Add(handle) then
                        let amount = int (Math.Clamp(value * share * left * shot.Shot.DamageScale, 1.0f, 1000000.0f))
                        let place =
                            if timeline.HeadDamageScale > 1.0f then
                                game.TryGetHeadPosition(Ped(handle)) |> Option.defaultValue position
                            else
                                position
                        ownBullets.Add(struct (shot.Shooter.Value, now, place))
                        ensureVictimLastKnown 0UL (Ped handle) |> ignore
                        if game.FireThrough(shot.Shooter, place, weapon, amount) then
                            penetratedCount <- penetratedCount + 1UL
                            lastCulpritHandle <- shot.Shooter.Value
                            lastVictimHandle <- handle
                            observeRule shot.Rule
                            observeStage "HitThroughCover"
        | _ -> ()

    let findWeakPoint radius (vehicle: Vehicle) impact direction =
        let topology = game.GetVehicleTopology(vehicle)
        if topology.IsElectric then
            if game.IsBelowMiddle(vehicle, impact) then Some VehicleHealthChannels.Engine else None
        else
            [ VehicleHealthChannels.PetrolTank; VehicleHealthChannels.Engine ]
            |> List.filter (fun channel -> (topology.HealthChannels &&& channel) = channel)
            |> List.choose (fun channel ->
                game.TryGetVehiclePart(vehicle, channel)
                |> Option.map (fun position -> channel, depthOf impact direction position, missDistance impact direction position))
            |> List.filter (fun (_, depth, miss) ->
                depth >= -stepBeforeImpact && depth <= vehicleDepth && miss <= radius)
            |> function
                | [] -> None
                | parts -> parts |> List.minBy (fun (_, _, miss) -> miss) |> fun (channel, _, _) -> Some channel

    let reduceVehicle (vehicle: Vehicle) channel change =
        match game.TryReduceVehicleHealth(vehicle, channel, change) with
        | None -> false
        | Some taken ->
            match vehicleStates.TryGetValue(vehicle.Value) with
            | true, state -> state.Known <- state.Known |> Map.change channel (Option.map (fun known -> known - taken))
            | _ -> ()
            true

    let measureVehicle (vehicle: Vehicle) weapon now =
        let current = game.ReadVehicleHealth(vehicle)
        let losses =
            match vehicleStates.TryGetValue(vehicle.Value) with
            | true, state when now - state.ReadAt <= vehicleReadingLifetime ->
                [ for KeyValue(channel, value) in current do
                      match Map.tryFind channel state.Known with
                      | Some known -> channel, known - value
                      | None -> () ]
            | _ ->
                let damage = game.TryGetWeaponDamage(weapon, 0u) |> Option.defaultValue 0.0f
                [ for KeyValue(channel, value) in current -> channel, min damage (vehicleHealthWhenNew - value) ]
        let state =
            match vehicleStates.TryGetValue(vehicle.Value) with
            | true, state -> state
            | _ ->
                let state = VehicleRuntimeState()
                vehicleStates.Add(vehicle.Value, state)
                state
        state.Known <- current
        state.ReadAt <- now
        losses |> List.filter (fun (_, loss) -> loss >= smallestVehicleLoss)

    let addVehicleLoss (shot: ShotContext) shooterState moment isStruck =
        match shot.VehicleLoss with
        | ValueSome loss when game.IsValidVehicle(loss.Damaged) ->
            for step in getSteps shot.Rule moment do
                let shares = step.Actions |> List.choose (function StepAction.AddDamage(DamagePart.VehicleLoss, share) -> Some share | _ -> None)
                if not shares.IsEmpty && isStruck step && isChosen shot shooterState step then
                    let share = List.sum shares
                    let changed = loss.Losses |> List.filter (fun (channel, lost) -> reduceVehicle loss.Damaged channel (fun current -> current - lost * share))
                    if not changed.IsEmpty then
                        vehiclesDamagedCount <- vehiclesDamagedCount + 1UL
                        observeRule shot.Rule
                        observeStage "VehicleDamageAdded"
        | _ -> ()

    let addWeakPointLoss (shot: ShotContext) shooterState =
        match shot.VehicleHit, shot.VehicleLoss with
        | ValueSome hit, ValueSome loss when hit.Struck.Value = loss.Damaged.Value && game.IsValidVehicle(hit.Struck) ->
            addVehicleLoss shot shooterState Moment.HitVehicleWeakPoint (fun step -> (findWeakPoint step.Within hit.Struck hit.At hit.Direction).IsSome)
        | _ -> ()

    let damageVehicle (shot: ShotContext) shooterState (hit: VehicleImpact) =
        let reduce radius change =
            match findWeakPoint radius hit.Struck hit.At hit.Direction with
            | Some channel when reduceVehicle hit.Struck channel change ->
                weakPointCount <- weakPointCount + 1UL
                observeRule shot.Rule
                observeStage $"VehicleWeakPoint.{channel}"
                true
            | _ -> false
        let damage = game.TryGetWeaponDamage(shot.Shot.Fired.WeaponHash, 0u) |> Option.defaultValue 0.0f
        for step in getSteps shot.Rule Moment.HitVehicleWeakPoint do
            let radius = step.Actions |> List.tryPick (function StepAction.DamagePart(_, radius) | StepAction.BurnPart radius -> Some radius | _ -> None)
            match radius with
            | Some distance when (findWeakPoint distance hit.Struck hit.At hit.Direction).IsSome && isChosen shot shooterState step ->
                step.Actions
                |> List.forall (function
                    | StepAction.DamagePart(multiplier, radius) -> reduce radius (fun current -> current - damage * multiplier)
                    | StepAction.BurnPart radius -> reduce radius (fun current -> min -1.0f current)
                    | _ -> true)
                |> ignore
            | _ -> ()

    let hitVehicle (shot: ShotContext) shooterState source impact now =
        match tryGetBulletLine shot.Shooter source impact with
        | Some struct (direction, _) ->
            game.FindBodiesOnPath(impact - direction * stepBeforeImpact, impact + direction * stepBeforeImpact)
            |> Seq.tryFind (fun body -> body.Vehicle.Value <> 0)
            |> Option.iter (fun body ->
                let hit = { Struck = body.Vehicle; At = impact; Direction = direction }
                shot.VehicleHit <- ValueSome hit
                for step in getSteps shot.Rule Moment.HitVehicle do
                    for action in step.Actions do
                        match action with
                        | StepAction.Penetrate(radius, share, fadeOver) when isChosen shot shooterState step ->
                            penetrate radius share fadeOver true shot source impact now
                        | _ -> ()
                damageVehicle shot shooterState hit
                addWeakPointLoss shot shooterState)
        | None -> ()

    let hitCover (shot: ShotContext) (shooterState: ShooterRuntimeState) source impact now =
        match getSteps shot.Rule Moment.HitCover, tryGetBulletLine shot.Shooter source impact with
        | [||], _
        | _, None -> ()
        | steps, Some struct (direction, _) ->
            let start = impact - direction * stepBeforeImpact
            for step in steps do
                for person in game.FindPeopleNear(shot.Shooter, impact, step.Within) do
                    let chest = game.GetChestPosition(person)
                    let isBehind =
                        depthOf impact direction chest > depthOfSurface &&
                        (game.IsPedInCover(person) || game.IsPathBlocked(start, chest, true))
                    if isBehind && game.CanReceiveSyntheticDamage(person) && effects.CanIgnite(person) && isChosen shot shooterState step then
                        if effects.RunPersonActions(step.Actions, person, PedDamageObservation.Empty, true, burnSeconds shot.Rule, now) then
                            firesSpreadCount <- firesSpreadCount + 1UL
                            observeRule shot.Rule
                            observeStage "FireSpread"

    let hitAnything (shot: ShotContext) shooterState source impact now =
        for step in getSteps shot.Rule Moment.HitAnything do
            let actions = step.Actions |> List.filter (fun action -> not action.IsBlastThrough)
            if not actions.IsEmpty && isChosen shot shooterState step then
                for action in actions do
                    match action with
                    | StepAction.Explode explosionType -> applyExplosionAt shot explosionType impact now
                    | StepAction.Penetrate(radius, share, fadeOver) -> penetrate radius share fadeOver false shot source impact now
                    | _ -> ()

    let findExplosions (rule: ComponentRule) =
        [ for step in getSteps rule Moment.HitAnything do
              if step.Chance.IsAlways then
                  for action in step.Actions do
                      match action with
                      | StepAction.Explode explosionType -> step, explosionType
                      | _ -> () ]

    let tryFindExplosion rule weapon =
        findExplosions rule |> List.tryPick (fun (step, explosionType) -> if isForWeapon weapon step then Some explosionType else None)

    let applyImpactEffect (shot: ShotContext) source impact now =
        match shooterStates.TryGetValue(shot.Shooter.Value) with
        | true, shooterState ->
            hitAnything shot shooterState source impact now
            if (getSteps shot.Rule Moment.HitVehicle).Length + (getSteps shot.Rule Moment.HitVehicleWeakPoint).Length <> 0 then
                hitVehicle shot shooterState source impact now
            hitCover shot shooterState source impact now
        | _ -> ()

    let decideWhenFired (shooter: Ped) (shooterState: ShooterRuntimeState) (rule: ComponentRule) weapon =
        match stepsDecidedWhenFired[rule.Effect] with
        | [||] -> Set.empty
        | steps ->
            let facts =
                { WeaponHash = weapon
                  Cadence = if rule.Effect = Mk2AmmoEffect.Tracer then Map.tryFind weapon configuration.Cadence else None
                  ClipAmmo = game.TryGetAmmoInClip(shooter, weapon)
                  ClipSize = game.GetMaxAmmoInClip(shooter, weapon)
                  IsReloading = game.IsReloading(shooter) }
            steps
            |> Array.filter (fun step -> isForWeapon weapon step && shooterState.Effects.DecideWhenFired(step, facts))
            |> Array.map _.Index
            |> Set

    let processGunShot (event: ShotUpdate) now =
        let shooter = Ped(event.ShooterHandle)
        match event.Shot, tryGetShooterState shooter now with
        | null, _
        | _, None -> ()
        | shot, Some shooterState ->
            match tryResolveRule shooter event.WeaponHash with
            | None -> ()
            | Some rule ->
                let passed = decideWhenFired shooter shooterState rule event.WeaponHash
                tryFindOpponent shooter shot
                |> Option.iter (fun victim -> ensureVictimLastKnown 0UL victim |> ignore)
                shots[shot] <-
                    ShotContext(
                        shot,
                        shooter,
                        rule,
                        passed,
                        now + shotLifetime)

    let processImpact (event: ShotUpdate) now =
        match tryFindShot event.Shot with
        | Some shot when shot.Shot.TryClaim(impactEffect) ->
            applyImpactEffect shot event.SourcePosition event.Position now
        | _ -> ()

    let shouldSuppressStandaloneShotgunDamage
        (rule: ComponentRule)
        shooterHandle
        victimHandle
        weaponHash
        now =
        if not (isPumpShotgunRule rule) then
            false
        else
            let key = struct (shooterHandle, victimHandle, weaponHash)
            match shotgunFallback.TryGetValue(key) with
            | true, previous when now - previous <= shotgunFallbackWindow -> true
            | _ ->
                shotgunFallback[key] <- now
                false

    let estimateObservation (event: ShotUpdate) (after: PedVitals) =
        let damage =
            if event.MagnitudeSource = DamageMagnitudeSource.DamageProcess &&
               Single.IsFinite(event.BaseDamage) && event.BaseDamage > 0f then
                int (Math.Round(double (min event.BaseDamage 100000f), MidpointRounding.AwayFromZero))
            else
                match game.TryGetWeaponDamage(event.WeaponHash, 0u) with
                | Some value when Single.IsFinite(value) && value > 0f -> int (min value 100000f)
                | _ -> 0
        let armourLoss = if after.Armour > 0 then damage else 0
        let healthLoss = damage - armourLoss
        { Before = PedVitals(after.Armour + armourLoss, after.Health + healthLoss)
          After = after
          ArmourLoss = armourLoss
          HealthLoss = healthLoss
          ObservedDamage = damage }

    let observeVictimDelta
        (event: ShotUpdate)
        (victim: Ped) =
        let after = game.ReadPedVitals(victim)
        match victimStates.TryGetValue(victim.Value) with
        | true, state when
            (state.VictimAddress = 0UL ||
             state.VictimAddress = event.VictimAddress) &&
            state.LastKnown.Health >= after.Health &&
            state.LastKnown.Armour >= after.Armour ->
            if state.VictimAddress = 0UL then
                state.VictimAddress <- event.VictimAddress
            let before = state.LastKnown
            let armourLoss = max 0 (before.Armour - after.Armour)
            let healthLoss = max 0 (before.Health - after.Health)
            let observedDamage = armourLoss + healthLoss
            let observation =
                {
                    Before = before
                    After = after
                    ArmourLoss = armourLoss
                    HealthLoss = healthLoss
                    ObservedDamage = observedDamage
                }
            lastBeforeHealth <- before.Health
            lastBeforeArmour <- before.Armour
            lastAfterHealth <- after.Health
            lastAfterArmour <- after.Armour
            lastObservedDamage <- observedDamage
            if observedDamage > 0 then
                victimDeltaObservedCount <- victimDeltaObservedCount + 1UL
            state, observation
        | true, _ ->
            let state = VictimRuntimeState(
                event.VictimAddress,
                victim,
                after)
            victimStates[victim.Value] <- state
            victimLastKnownCreatedCount <- victimLastKnownCreatedCount + 1UL
            lastBeforeHealth <- after.Health
            lastBeforeArmour <- after.Armour
            lastAfterHealth <- after.Health
            lastAfterArmour <- after.Armour
            let estimated = estimateObservation event after
            lastObservedDamage <- estimated.ObservedDamage
            state, estimated
        | _ ->
            let state = VictimRuntimeState(
                event.VictimAddress,
                victim,
                after)
            victimStates.Add(victim.Value, state)
            victimLastKnownCreatedCount <- victimLastKnownCreatedCount + 1UL
            lastBeforeHealth <- after.Health
            lastBeforeArmour <- after.Armour
            lastAfterHealth <- after.Health
            lastAfterArmour <- after.Armour
            let estimated = estimateObservation event after
            lastObservedDamage <- estimated.ObservedDamage
            state, estimated

    let paperDamageEnabled (rule: ComponentRule) = (getSteps rule Moment.HitWithoutDamage).Length <> 0

    let tryResolvePaperDamage
        (rule: ComponentRule)
        (event: ShotUpdate) =
        if not (paperDamageEnabled rule) then
            None
        elif event.MagnitudeSource = DamageMagnitudeSource.DamageProcess &&
             Single.IsFinite(event.BaseDamage) &&
             event.BaseDamage > 0f then
            Some event.BaseDamage
        else
            match
                game.TryGetWeaponDamage(
                    event.WeaponHash,
                    rule.ComponentHash)
            with
            | Some value when Single.IsFinite(value) && value > 0f -> Some value
            | _ ->
                match game.TryGetWeaponDamage(event.WeaponHash, 0u) with
                | Some value when Single.IsFinite(value) && value > 0f -> Some value
                | _ -> None

    let canSettleDamage
        (victim: Ped)
        (observation: PedDamageObservation)
        paperDamage =
        game.IsDead(victim) ||
        observation.ObservedDamage > 0 ||
        Option.isSome paperDamage

    let applyDamageSettlement
        (rule: ComponentRule)
        (isChosen: FormulaStep -> bool)
        isLethal
        (victim: Ped)
        (observation: PedDamageObservation)
        paperDamage
        now =
        let isDead = game.IsDead(victim)
        let run isLocked =
            let mutable changed = false
            for step in getSteps rule Moment.HitPerson do
                let ignites = step.Actions |> List.exists _.IsIgnite
                if (not ignites || effects.CanIgnite(victim)) && isChosen step then
                    changed <- effects.RunPersonActions(step.Actions, victim, observation, isLocked, burnSeconds rule, now) || changed
            changed
        if isDead then
            if game.ReadPedVitals(victim).Armour > 0 then game.SetPedArmour(victim, 0)
            run true |> ignore
            effects.KeepFireOfDead(victim, burnSeconds rule, now) |> ignore
            true
        elif not (game.CanReceiveSyntheticDamage(victim)) then false
        elif isLethal then run true
        elif observation.ObservedDamage > 0 then run false
        else
            match paperDamage with
            | Some baseDamage ->
                let mutable changed = false
                for step in getSteps rule Moment.HitWithoutDamage do
                    if isChosen step then
                        for action in step.Actions do
                            match action with
                            | StepAction.PierceArmour(healthShare, _) ->
                                changed <- effects.HitWithoutDamage(victim, baseDamage, healthShare) || changed
                            | _ -> ()
                changed
            | None -> false

    let applyObservedSettlement rule isChosen isLethal victim observation paperDamage now =
        settlementAttemptedCount <- settlementAttemptedCount + 1UL
        observeStage "SettlementAttempted"
        if applyDamageSettlement rule isChosen isLethal victim observation paperDamage now then
            settlementAppliedCount <- settlementAppliedCount + 1UL
            observeStage "SettlementApplied"
            true
        else
            settlementNoChangeCount <- settlementNoChangeCount + 1UL
            observeStage "SettlementNoChange"
            false

    let forgetVictim (event: ShotUpdate) = victimStates.Remove(event.VictimHandle) |> ignore

    let settleDamage (event: ShotUpdate) (shooter: Ped) (shooterState: ShooterRuntimeState) (resolvedRule: ComponentRule) now =
        damageReceivedCount <- damageReceivedCount + 1UL
        observeDamage event "DamageReceived"
        if event.MagnitudeSource = DamageMagnitudeSource.DamageProcess &&
           Single.IsFinite(event.BaseDamage) &&
           event.BaseDamage > 0f then
            magnitudeAvailableCount <- magnitudeAvailableCount + 1UL
        else
            magnitudeUnavailableCount <- magnitudeUnavailableCount + 1UL

        let victim = Ped(event.VictimHandle)
        if not (game.IsValidPed(victim)) then
            victimRejectedCount <- victimRejectedCount + 1UL
            observeStage "VictimRejected"
        else
            let isLethal =
                event.DamageScale > 1f ||
                (timeline.HeadDamageScale > 1f &&
                 not (isNull event.Hit) &&
                 event.Hit.ReadBone(fun () -> game.TryReadDamageBone(victim)) = BoneTag.Head)
            let victimState, measured = observeVictimDelta event victim
            let observation =
                if measured.ObservedDamage = 0 && not (paperDamageEnabled resolvedRule) && not (game.IsDead(victim)) then
                    estimateObservation event measured.After
                else
                    measured
            let mutable committedVitals = observation.After
            ruleMatchedCount <- ruleMatchedCount + 1UL
            observeRule resolvedRule
            observeStage "RuleMatched"
            let paperDamage =
                tryResolvePaperDamage resolvedRule event
            match tryFindShot event.Shot with
            | Some shot ->
                shotMatchedCount <- shotMatchedCount + 1UL
                observeRule shot.Rule
                observeStage "ShotMatched"
                tryFindExplosion shot.Rule event.WeaponHash
                |> Option.iter (fun explosionType -> applyExplosionAt shot explosionType (resolveExplosionPosition shot victim) now)
                if canSettleDamage victim observation paperDamage &&
                   shot.Shot.TryClaim($"{damageEffect}.{victim.Value}") then
                    if applyObservedSettlement
                        shot.Rule
                        (isChosen shot shooterState)
                        isLethal
                        victim
                        observation
                        paperDamage
                        now then
                        committedVitals <- game.ReadPedVitals(victim)
            | None ->
                shotNotMatchedCount <- shotNotMatchedCount + 1UL
                observeStage "ShotNotMatched"
                if canSettleDamage victim observation paperDamage &&
                   not (
                       shouldSuppressStandaloneShotgunDamage
                           resolvedRule
                           shooter.Value
                           victim.Value
                           event.WeaponHash
                           now) then
                    match tryFindExplosion resolvedRule event.WeaponHash with
                    | Some explosionType ->
                        let position = game.TryGetLastImpact(shooter) |> Option.defaultWith (fun () -> game.GetPosition(victim))
                        game.AddOwnedExplosion(shooter, position, explosionType)
                    | None -> ()
                    if applyObservedSettlement
                        resolvedRule
                        (fun step -> isForWeapon event.WeaponHash step && shooterState.Effects.DecideNow(step))
                        isLethal
                        victim
                        observation
                        paperDamage
                        now then
                        committedVitals <- game.ReadPedVitals(victim)
            if isLethal then forgetVictim event
            else victimState.LastKnown <- committedVitals

    let settleVehicle (event: ShotUpdate) (vehicle: Vehicle) shooterState (rule: ComponentRule) now =
        let addsLoss (step: FormulaStep) = step.Actions |> List.exists (function StepAction.AddDamage(DamagePart.VehicleLoss, _) -> true | _ -> false)
        if getSteps rule Moment.HitVehicle |> Array.exists addsLoss || getSteps rule Moment.HitVehicleWeakPoint |> Array.exists addsLoss then
            let losses = measureVehicle vehicle event.WeaponHash now
            match tryFindShot event.Shot with
            | Some shot when not losses.IsEmpty && ValueOption.isNone shot.VehicleLoss ->
                shot.VehicleLoss <- ValueSome { Damaged = vehicle; Losses = losses }
                addVehicleLoss shot shooterState Moment.HitVehicle (fun _ -> true)
                addWeakPointLoss shot shooterState
            | _ -> ()

    let readVehicleAgain (event: ShotUpdate) now =
        match vehicleStates.TryGetValue(event.VictimHandle) with
        | true, state when game.IsValidVehicle(Vehicle(event.VictimHandle)) ->
            state.Known <- game.ReadVehicleHealth(Vehicle(event.VictimHandle))
            state.ReadAt <- now
        | _ -> ()

    let processDamage (event: ShotUpdate) now =
        let shooter = Ped(event.ShooterHandle)
        match tryGetShooterState shooter now with
        | None -> forgetVictim event
        | Some shooterState ->
            match tryResolveRule shooter event.WeaponHash with
            | None -> forgetVictim event
            | Some rule when game.IsValidVehicle(Vehicle(event.VictimHandle)) -> settleVehicle event (Vehicle(event.VictimHandle)) shooterState rule now
            | Some rule -> settleDamage event shooter shooterState rule now

    let processUpdates now =
        let mutable remaining = maximumEventsPerTick
        let mutable update = Unchecked.defaultof<ShotUpdate>
        while remaining > 0 && updates.TryRead(&update) do
            remaining <- remaining - 1
            match update.Stage with
            | ShotStage.Aimed -> processAim update
            | ShotStage.Fired when isKnownWeapon update.WeaponHash -> processGunShot update now
            | ShotStage.Impact when isKnownWeapon update.WeaponHash -> processImpact update now
            | ShotStage.Damaged when isKnownWeapon update.WeaponHash -> processDamage update now
            | ShotStage.Damaged ->
                forgetVictim update
                readVehicleAgain update now
            | _ -> ()

    let pruneShots now =
        shotKeysToRemove.Clear()
        for pair in shots do
            if now > pair.Value.ExpiresAt then shotKeysToRemove.Add(pair.Key)
        for key in shotKeysToRemove do shots.Remove(key) |> ignore

    let pruneShooters now =
        shooterHandlesToRemove.Clear()
        for pair in shooterStates do
            if now - pair.Value.LastSeenAt >= shooterStateLifetime then
                shooterHandlesToRemove.Add(pair.Key)
        for handle in shooterHandlesToRemove do
            match shooterStates.TryGetValue(handle) with
            | true, state -> state.Effects.Clear()
            | _ -> ()
            shooterStates.Remove(handle) |> ignore
            resolvedRuleKeysToRemove.Clear()
            for pair in resolvedRuleCache do
                let struct (shooterHandle, _) = pair.Key
                if shooterHandle = handle then
                    resolvedRuleKeysToRemove.Add(pair.Key)
            for key in resolvedRuleKeysToRemove do
                resolvedRuleCache.Remove(key) |> ignore

    let pruneVictims () =
        victimHandlesToRemove.Clear()
        for pair in victimStates do
            if not (game.IsValidPed(pair.Value.Victim)) then
                victimHandlesToRemove.Add(pair.Key)
        for handle in victimHandlesToRemove do
            victimStates.Remove(handle) |> ignore

    let pruneVehicles now =
        vehicleHandlesToRemove.Clear()
        for pair in vehicleStates do
            if now - pair.Value.ReadAt > vehicleReadingLifetime then vehicleHandlesToRemove.Add(pair.Key)
        for handle in vehicleHandlesToRemove do vehicleStates.Remove(handle) |> ignore

    let pruneShotgunFallback now =
        shotgunKeysToRemove.Clear()
        for pair in shotgunFallback do
            if now - pair.Value > TimeSpan.FromSeconds 1.0 then
                shotgunKeysToRemove.Add(pair.Key)
        for key in shotgunKeysToRemove do
            shotgunFallback.Remove(key) |> ignore

    member _.ActivityCount = activityCount

    member _.CreateDiagnosticPayload() =
        let low = lowLevelEvents.Diagnostics
        let weaponHashText = lastWeaponHash.ToString("X8")
        let componentHashText = lastComponentHash.ToString("X8")
        String.Join(
            ";",
            [|
                $"LLE.DamageRaw={low.DamageRaw}"
                $"LLE.DamagePublished={low.DamagePublished}"
                $"LLE.DamageDropped={low.DamageDropped}"
                $"LLE.DamageIdentityQueued={low.DamageIdentityQueued}"
                $"LLE.DamageVictimIdentityResolved={low.DamageVictimIdentityResolved}"
                $"LLE.DamageCulpritIdentityResolved={low.DamageCulpritIdentityResolved}"
                $"LLE.DamageVictimIdentityExpired={low.DamageVictimIdentityExpired}"
                $"LLE.DamageCulpritIdentityExpired={low.DamageCulpritIdentityExpired}"
                $"LLE.DamageIdentityPending={low.DamageIdentityPending}"
                $"LLE.DamageMagnitudeAvailable={low.DamageMagnitudeAvailable}"
                $"LLE.DamageMagnitudeUnavailable={low.DamageMagnitudeUnavailable}"
                $"LLE.GunAimedAtRaw={low.GunAimedAtRaw}"
                $"LLE.GunAimedAtReaction={low.GunAimedAtReaction}"
                $"LLE.GunAimedAtGroup={low.GunAimedAtGroup}"
                $"LLE.GunAimedAtGlobal={low.GunAimedAtGlobal}"
                $"LLE.GunAimedAtPublished={low.GunAimedAtPublished}"
                $"LLE.GunAimedAtMissingSource={low.GunAimedAtMissingSource}"
                $"LLE.GunAimedAtMissingTarget={low.GunAimedAtMissingTarget}"
                $"Mk2.AimAccepted={aimAcceptedCount}"
                $"Mk2.VictimStates={victimStates.Count}"
                $"Mk2.VictimLastKnownCreated={victimLastKnownCreatedCount}"
                $"Mk2.VictimLastKnownReused={victimLastKnownReusedCount}"
                $"Mk2.VictimLastKnownRefreshed={victimLastKnownRefreshedCount}"
                $"Mk2.VictimDeltaObserved={victimDeltaObservedCount}"
                $"Mk2.DamageReceived={damageReceivedCount}"
                $"Mk2.VictimRejected={victimRejectedCount}"
                $"Mk2.RuleMatched={ruleMatchedCount}"
                $"Mk2.ShotMatched={shotMatchedCount}"
                $"Mk2.ShotNotMatched={shotNotMatchedCount}"
                $"Mk2.MagnitudeAvailable={magnitudeAvailableCount}"
                $"Mk2.MagnitudeUnavailable={magnitudeUnavailableCount}"
                $"Mk2.SettlementAttempted={settlementAttemptedCount}"
                $"Mk2.SettlementApplied={settlementAppliedCount}"
                $"Mk2.SettlementNoChange={settlementNoChangeCount}"
                $"Mk2.PeopleHitThroughCover={penetratedCount}"
                $"Mk2.VehicleWeakPointsHit={weakPointCount}"
                $"Mk2.VehiclesDamagedMore={vehiclesDamagedCount}"
                $"Mk2.PeopleBlastedThroughCover={blastedCount}"
                $"Mk2.FiresSpread={firesSpreadCount}"
                $"Mk2.PeopleForcedOut={effects.PeopleForcedOut}"
                $"Last.Stage={lastStage}"
                $"Last.CulpritHandle={lastCulpritHandle}"
                $"Last.VictimHandle={lastVictimHandle}"
                $"Last.WeaponHash=0x{weaponHashText}"
                $"Last.ComponentHash=0x{componentHashText}"
                $"Last.ComponentName={lastComponentName}"
                $"Last.Effect={lastEffect}"
                $"Last.BeforeHealth={lastBeforeHealth}"
                $"Last.BeforeArmour={lastBeforeArmour}"
                $"Last.AfterHealth={lastAfterHealth}"
                $"Last.AfterArmour={lastAfterArmour}"
                $"Last.ObservedDamage={lastObservedDamage}"
                $"Last.BaseDamage={lastBaseDamage}"
                $"Last.MagnitudeSource={lastMagnitudeSource}"
            |])

    member _.Advance(now: TimeSpan) =
        ObjectDisposedException.ThrowIf(disposed, typeof<Mk2Runtime>)
        if continuityBroken() then discardBufferedInput()
        processUpdates now
        if now >= nextMaintenanceAt then
            nextMaintenanceAt <- now + TimeSpan.FromSeconds(1.0)
            pruneShots now
            pruneShooters now
            pruneVictims()
            pruneVehicles now
            pruneShotgunFallback now
        if blasts.Count > 0 then blastThroughCover now
        effects.Advance(now)

    member _.ApplyAmmo(victim: Ped, ammo: Mk2Ammo, damage: int, now: TimeSpan) =
        if not (game.IsHuman(victim)) || game.IsDead(victim) then invalidOp $"{victim.Value} is not a living person."
        if damage < 1 || damage > 10000 then invalidArg "damage" "Damage is a number from 1 to 10000."
        let effect =
            match ammo with
            | Mk2Ammo.Explosive -> Mk2AmmoEffect.Explosive
            | Mk2Ammo.HollowPoint -> Mk2AmmoEffect.HollowPoint
            | Mk2Ammo.ArmorPiercing -> Mk2AmmoEffect.ArmorPiercing
            | Mk2Ammo.Incendiary -> Mk2AmmoEffect.Incendiary
            | Mk2Ammo.FullMetalJacket -> Mk2AmmoEffect.FullMetalJacket
            | Mk2Ammo.Tracer -> Mk2AmmoEffect.Tracer
            | _ -> invalidArg "ammo" "Unknown ammunition."
        let before = game.ReadPedVitals(victim)
        let rule =
            { ComponentName = "Console"
              ComponentHash = 0u
              Effect = effect }
        match findExplosions rule with
        | (_, explosionType) :: _ -> game.AddOwnedExplosion(game.GetPlayerPed(), game.GetPosition(victim), explosionType)
        | [] ->
            game.ApplyDamage(victim, damage)
            let after = game.ReadPedVitals(victim)
            let armourLoss = max 0 (before.Armour - after.Armour)
            let healthLoss = max 0 (before.Health - after.Health)
            let observation =
                { Before = before
                  After = after
                  ArmourLoss = armourLoss
                  HealthLoss = healthLoss
                  ObservedDamage = armourLoss + healthLoss }
            applyDamageSettlement rule (fun step -> not step.Chance.IsNever) false victim observation None now |> ignore
        let result = game.ReadPedVitals(victim)
        $"{ammo} on {victim.Value}: health {before.Health} -> {result.Health}, armour {before.Armour} -> {result.Armour}."

    member _.Stop() =
        if not disposed then
            disposed <- true
            updates.Dispose()
            for declaration in explosives do declaration.Dispose()
            effects.StopFires()