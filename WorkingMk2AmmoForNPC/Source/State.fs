namespace WorkingMk2AmmoForNPC.Source

open System
open System.Collections.Generic
open System.Numerics
open LowLevelEvents.Source
open StandardGameOperations.Source

[<Sealed>]
type private MagazineState() =
    member val Initialized = false with get, set
    member val LastClipAmmo : int option = None with get, set
    member val ShotNumber = 0 with get, set
    member val Quota = MagazineQuotaState()

[<Struct>]
type internal ShotFacts =
    { WeaponHash: uint32
      Cadence: TracerCadence option
      ClipAmmo: int option
      ClipSize: int
      IsReloading: bool }

[<Sealed>]
type internal ShooterState() =
    let ignitions = Dictionary<int, WeibullIgnitionState>()
    let magazines = Dictionary<struct (int * uint32), MagazineState>()

    let getOrAdd (items: Dictionary<'key, 'value>) key create =
        match items.TryGetValue(key) with
        | true, value -> value
        | _ ->
            let value = create ()
            items.Add(key, value)
            value

    member _.DecideWhenFired(step: FormulaStep, facts: ShotFacts) =
        let magazine = getOrAdd magazines (struct (step.Index, facts.WeaponHash)) MagazineState
        let rate = match step.Chance with | Chance.FixedQuota value -> value | _ -> 0.0
        let isReloaded =
            facts.IsReloading ||
            match magazine.LastClipAmmo, facts.ClipAmmo with
            | Some previous, Some current -> current > previous
            | _ -> false
        if not magazine.Initialized || isReloaded then
            magazine.Initialized <- true
            magazine.ShotNumber <- 0
            magazine.Quota.Reset(max 1 facts.ClipSize, rate)
        magazine.ShotNumber <- magazine.ShotNumber + 1
        if facts.ClipAmmo.IsSome then magazine.LastClipAmmo <- facts.ClipAmmo
        match step.Chance with
        | Chance.FixedQuota _ -> rate >= 1.0 || (rate > 0.0 && magazine.Quota.TakeNext())
        | _ -> facts.Cadence |> Option.exists (fun cadence -> not (TracerCadence.isTracerShot magazine.ShotNumber cadence))

    member _.DecideNow(step: FormulaStep) =
        match step.Chance with
        | Chance.Always -> true
        | Chance.Weibull profile -> (getOrAdd ignitions step.Index (fun () -> WeibullIgnitionState(profile))).TryNext()
        | _ -> false

    member _.Clear() =
        ignitions.Clear()
        magazines.Clear()

[<Sealed>]
type internal ShooterRuntimeState(
    ped: Ped,
    firstSeenAt: TimeSpan) =
    member _.Ped = ped
    member val Effects = ShooterState()
    member val LastSeenAt = firstSeenAt with get, set

[<Sealed>]
type internal VictimRuntimeState(
    victimAddress: uint64,
    victim: Ped,
    lastKnown: PedVitals) =
    member val VictimAddress = victimAddress with get, set
    member _.Victim = victim
    member val LastKnown = lastKnown with get, set

[<Struct; NoComparison>]
type internal PedDamageObservation =
    {
        Before: PedVitals
        After: PedVitals
        ArmourLoss: int
        HealthLoss: int
        ObservedDamage: int
    }
    static member Empty =
        { Before = PedVitals(0, 0)
          After = PedVitals(0, 0)
          ArmourLoss = 0
          HealthLoss = 0
          ObservedDamage = 0 }

[<Struct; NoComparison>]
type internal VehicleImpact =
    { Struck: Vehicle
      At: Vector3
      Direction: Vector3 }

[<Struct; NoComparison>]
type internal VehicleLoss =
    { Damaged: Vehicle
      Losses: (VehicleHealthChannels * single) list }

[<Sealed>]
type internal VehicleRuntimeState() =
    member val Known : Map<VehicleHealthChannels, single> = Map.empty with get, set
    member val ReadAt = TimeSpan.Zero with get, set

[<Struct; NoComparison>]
type internal PersonBehindCover =
    { Person: Ped
      Before: PedVitals
      Damage: single }

[<NoComparison>]
type internal PendingBlast =
    { DueAt: TimeSpan
      People: PersonBehindCover list }

[<Sealed>]
type internal ShotContext(
    shot: Shot,
    shooter: Ped,
    rule: ComponentRule,
    passed: Set<int>,
    expiresAt: TimeSpan) =
    member _.Shot = shot
    member _.Shooter = shooter
    member _.Rule = rule
    member _.Passed = passed
    member _.ExpiresAt = expiresAt
    member val PeopleReached = HashSet<int>()
    member val VehicleHit : VehicleImpact voption = ValueNone with get, set
    member val VehicleLoss : VehicleLoss voption = ValueNone with get, set