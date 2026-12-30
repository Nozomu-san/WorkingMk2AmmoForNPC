namespace WorkingMk2AmmoForNPC.Source

open System

[<RequireQualifiedAccess>]
type internal Mk2AmmoEffect =
    | Explosive
    | HollowPoint
    | ArmorPiercing
    | Incendiary
    | FullMetalJacket
    | Tracer
    | GameAmmo of name: string

type internal Mk2Ammo =
    | Explosive = 0
    | HollowPoint = 1
    | ArmorPiercing = 2
    | Incendiary = 3
    | FullMetalJacket = 4
    | Tracer = 5

[<Struct>]
type internal TracerCadence =
    { FirstTracerShot: int
      RepeatInterval: int }

[<RequireQualifiedAccess>]
module internal TracerCadence =
    let isTracerShot (oneBasedShotNumber: int) (cadence: TracerCadence) =
        oneBasedShotNumber >= cadence.FirstTracerShot &&
        (oneBasedShotNumber - cadence.FirstTracerShot) % cadence.RepeatInterval = 0

[<Struct>]
type internal ComponentRule =
    { ComponentName: string
      ComponentHash: uint32
      Effect: Mk2AmmoEffect }

[<RequireQualifiedAccess>]
type internal Moment =
    | HitAnything
    | HitVehicle
    | HitPerson
    | HitWithoutDamage
    | HitCover
    | HitVehicleWeakPoint
    | DiedOnFire

[<Struct>]
type internal WeibullIgnitionProfile =
    { TargetRate: double
      Fairness: double
      Q: double }

[<RequireQualifiedAccess>]
type internal Chance =
    | Always
    | Never
    | Weibull of WeibullIgnitionProfile
    | FixedQuota of rate: double
    | NonTracer

[<RequireQualifiedAccess>]
type internal DamagePart =
    | Damage
    | HealthLoss
    | ArmourLoss
    | VehicleLoss

[<RequireQualifiedAccess>]
type internal StepAction =
    | AddDamage of part: DamagePart * share: single
    | PierceArmour of healthShare: single * armourShare: single
    | KeepDamage of share: single
    | Ignite of seconds: double * leavesVehicle: bool
    | Explode of explosionType: int
    | BlastThrough of radius: single * share: single
    | Penetrate of radius: single * share: single * fadeOver: single voption
    | DamagePart of multiplier: single * radius: single
    | BurnPart of radius: single
    | BurnBody of seconds: double

type internal FormulaStep =
    { Index: int
      Ammo: Mk2AmmoEffect
      Moment: Moment
      Chance: Chance
      Weapons: Set<uint32>
      Within: single
      Actions: StepAction list }
    member this.IsDecidedWhenFired =
        match this.Chance with
        | Chance.FixedQuota _
        | Chance.NonTracer -> true
        | _ -> false

[<RequireQualifiedAccess>]
module internal Mk2Catalog =
    let all =
        [ Mk2AmmoEffect.ArmorPiercing
          Mk2AmmoEffect.Explosive
          Mk2AmmoEffect.FullMetalJacket
          Mk2AmmoEffect.HollowPoint
          Mk2AmmoEffect.Incendiary
          Mk2AmmoEffect.Tracer ]

    let moments =
        [ Moment.HitAnything
          Moment.HitVehicle
          Moment.HitPerson
          Moment.HitWithoutDamage
          Moment.HitCover
          Moment.HitVehicleWeakPoint
          Moment.DiedOnFire ]

[<RequireQualifiedAccess>]
module internal Hashing =
    let tryJoaat (originalName: string) =
        if String.IsNullOrWhiteSpace(originalName) then
            None
        else
            let mutable hash = 0u
            let mutable valid = true
            for character in originalName do
                let lowered = Char.ToLowerInvariant(character)
                if int lowered > 0x7F then
                    valid <- false
                elif valid then
                    hash <- hash + uint32 (byte lowered)
                    hash <- hash + (hash <<< 10)
                    hash <- hash ^^^ (hash >>> 6)
            if not valid then
                None
            else
                hash <- hash + (hash <<< 3)
                hash <- hash ^^^ (hash >>> 11)
                hash <- hash + (hash <<< 15)
                if hash = 0u then None else Some hash

    let joaat originalName =
        tryJoaat originalName |> Option.defaultValue 0u

[<Struct>]
type internal OriginalComponentBinding =
    { ComponentName: string
      Effect: Mk2AmmoEffect }