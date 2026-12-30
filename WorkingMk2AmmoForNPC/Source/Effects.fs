namespace WorkingMk2AmmoForNPC.Source

open System
open System.Collections.Generic
open StandardGameOperations.Source

[<Sealed>]
type private FireState(victim: Ped, startedAt: TimeSpan, seconds: double, burnSeconds: double option) =
    member _.Victim = victim
    member _.StartedAt = startedAt
    member _.BurnSeconds = burnSeconds
    member val Deadline = startedAt + TimeSpan.FromSeconds seconds with get, set
    member val DiedAt: TimeSpan voption = ValueNone with get, set
    member val IsLeaving = false with get, set

[<Sealed>]
type internal Mk2Effects(game: GameAccess) =
    do ArgumentNullException.ThrowIfNull(game)

    let timeToCatchFire = TimeSpan.FromMilliseconds 500.0
    let fires = Dictionary<int, FireState>()
    let finished = ResizeArray<int>()
    let mutable forcedOut = 0UL

    let toDamageUnits (value: single) =
        if not (Single.IsFinite(value)) || value <= 0f then 0
        else int (Math.Min(Math.Round(double value, MidpointRounding.AwayFromZero), double Int32.MaxValue))

    let change victim armourChange healthChange =
        let vitals = game.ReadPedVitals(victim)
        let armour = max 0 (vitals.Armour + armourChange)
        let health = max 0 (vitals.Health + healthChange)
        if armour <> vitals.Armour then game.SetPedArmour(victim, armour)
        if health <> vitals.Health then game.SetPedHealth(victim, health)
        armour <> vitals.Armour || health <> vitals.Health

    let addDamage victim (observation: PedDamageObservation) part share =
        match part with
        | DamagePart.HealthLoss -> change victim 0 -(toDamageUnits (single observation.HealthLoss * share))
        | DamagePart.ArmourLoss -> change victim -(toDamageUnits (single observation.ArmourLoss * share)) 0
        | DamagePart.Damage ->
            let amount = toDamageUnits (single observation.ObservedDamage * share)
            let stopped = min amount (game.ReadPedVitals(victim).Armour)
            change victim -stopped -(amount - stopped)
        | DamagePart.VehicleLoss -> false

    let pierceArmour victim (observation: PedDamageObservation) healthShare armourShare =
        let damage = single observation.ObservedDamage
        if observation.ObservedDamage <= 0 || observation.Before.Armour <= 0 then false
        else
            let armourLoss = min observation.Before.Armour (toDamageUnits (damage * armourShare))
            let healthLoss = toDamageUnits (damage * healthShare)
            change victim (observation.ArmourLoss - armourLoss) (observation.HealthLoss - healthLoss)

    let keepDamage victim (observation: PedDamageObservation) share =
        let returned loss = toDamageUnits (single loss * (1f - share))
        change victim (returned observation.ArmourLoss) (returned observation.HealthLoss) |> ignore
        true

    let isBurning (victim: Ped) = fires.ContainsKey(victim.Value) || game.IsOnFire(victim)

    let ignite (victim: Ped) now seconds leavesVehicle burnSeconds =
        if fires.ContainsKey(victim.Value) || not (game.StartFire(victim)) then false
        else
            let state = FireState(victim, now, seconds, burnSeconds)
            if leavesVehicle && game.IsInVehicle(victim) && game.JumpOut(victim) then
                state.IsLeaving <- true
                forcedOut <- forcedOut + 1UL
            fires.TryAdd(victim.Value, state)

    let die (state: FireState) now =
        if ValueOption.isNone state.DiedAt then
            state.DiedAt <- ValueSome now
            state.BurnSeconds |> Option.iter (fun seconds -> state.Deadline <- now + TimeSpan.FromSeconds seconds)

    let keepBurningOutside (state: FireState) =
        if not (game.IsInVehicle(state.Victim)) then
            state.IsLeaving <- false
            game.StartFire(state.Victim) |> ignore

    member _.PeopleForcedOut = forcedOut

    member _.CanIgnite(victim: Ped) = not (isBurning victim)

    member _.RunPersonActions(
        actions: StepAction list,
        victim: Ped,
        observation: PedDamageObservation,
        isLocked: bool,
        burnSeconds: double option,
        now: TimeSpan) =
        let mutable changed = false
        let run action =
            match action with
            | StepAction.Ignite(seconds, leavesVehicle) ->
                let isLit = ignite victim now seconds leavesVehicle burnSeconds
                changed <- changed || isLit
                isLit
            | _ when isLocked -> true
            | StepAction.AddDamage(part, share) ->
                let isAdded = addDamage victim observation part share
                changed <- changed || isAdded
                isAdded
            | StepAction.PierceArmour(healthShare, armourShare) ->
                let isPierced = pierceArmour victim observation healthShare armourShare
                changed <- changed || isPierced
                isPierced
            | StepAction.KeepDamage share -> keepDamage victim observation share
            | _ -> false
        actions |> List.forall run |> ignore
        changed

    member _.HitWithoutDamage(victim: Ped, baseDamage: single, healthShare: single) =
        change victim 0 -(toDamageUnits (baseDamage * healthShare))

    member _.Blast(victim: Ped, damage: single) =
        let amount = toDamageUnits damage
        let armour = game.ReadPedVitals(victim).Armour
        let stopped = min amount armour
        if stopped > 0 then game.SetPedArmour(victim, armour - stopped)
        if amount > stopped then game.ApplyDamage(victim, amount - stopped)
        amount > 0

    member _.KeepFireOfDead(victim: Ped, burnSeconds: double option, now: TimeSpan) =
        if burnSeconds.IsSome && not (fires.ContainsKey(victim.Value)) && game.IsOnFire(victim) then
            fires.Add(victim.Value, FireState(victim, now, burnSeconds.Value, burnSeconds))
        match fires.TryGetValue(victim.Value) with
        | true, state ->
            die state now
            true
        | _ -> false

    member _.StopFires() =
        for state in fires.Values do
            if game.IsValidPed(state.Victim) then game.StopFire(state.Victim)
        fires.Clear()

    member _.Advance(now: TimeSpan) =
        if fires.Count > 0 then
            finished.Clear()
            for KeyValue(handle, state) in fires do
                let isValid = game.IsValidPed(state.Victim)
                if isValid && state.IsLeaving then keepBurningOutside state
                if not isValid then finished.Add(handle)
                elif not state.IsLeaving && now - state.StartedAt > timeToCatchFire && not (game.IsOnFire(state.Victim)) then finished.Add(handle)
                else
                    if game.IsDead(state.Victim) then die state now
                    if now >= state.Deadline then
                        game.StopFire(state.Victim)
                        finished.Add(handle)
            for handle in finished do fires.Remove(handle) |> ignore