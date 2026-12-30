namespace WorkingMk2AmmoForNPC.Source

open System
open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open StandardJsonConfiguration.Source

[<AllowNullLiteral; Sealed>]
type internal ChanceEntry() =
    [<JsonInclude>] member val Type = "" with get, set
    [<JsonInclude; JsonExtensionData>] member val Settings: Dictionary<string, JsonElement> = Dictionary() with get, set

[<AllowNullLiteral; Sealed>]
type internal ActionEntry() =
    [<JsonInclude>] member val Action = "" with get, set
    [<JsonInclude; JsonExtensionData>] member val Settings: Dictionary<string, JsonElement> = Dictionary() with get, set

[<AllowNullLiteral; Sealed>]
type internal StepEntry() =
    [<JsonInclude>] member val Ammo: string = null with get, set
    [<JsonInclude>] member val Weapons: string array = null with get, set
    [<JsonInclude>] member val When = "" with get, set
    [<JsonInclude>] member val Within: Nullable<double> = Nullable() with get, set
    [<JsonInclude>] member val Chance: ChanceEntry = null with get, set
    [<JsonInclude>] member val Do: ActionEntry array = [||] with get, set

[<AllowNullLiteral; Sealed>]
type internal CadenceEntry() =
    [<JsonInclude>] member val Weapon = "" with get, set
    [<JsonInclude>] member val First = 1 with get, set
    [<JsonInclude>] member val Every = 1 with get, set

[<AllowNullLiteral; Sealed>]
type internal FormulaFile() =
    [<JsonInclude>] member val Type = "" with get, set
    [<JsonInclude>] member val Ammo: string = null with get, set
    [<JsonInclude>] member val Enabled = true with get, set
    [<JsonInclude>] member val Cadence: CadenceEntry array = null with get, set
    [<JsonInclude>] member val Steps: StepEntry array = null with get, set
    [<JsonIgnore>] member val Source = "" with get, set
    [<JsonIgnore>] member val Files: FormulaFile list = [] with get, set

    interface IJsonSourced with
        member this.Source with get () = this.Source and set value = this.Source <- value

    member this.Is(kind: string) = kind.Equals(this.Type, StringComparison.OrdinalIgnoreCase)

[<RequireQualifiedAccess>]
module internal Addons =
    let private same (left: string) (right: string) = left.Equals(right, StringComparison.OrdinalIgnoreCase)

    let private find items (name: string) =
        items |> List.tryFind (fun (known: string, _) -> not (isNull name) && same known name) |> Option.map snd

    let private number name fallback isValid (settings: Dictionary<string, JsonElement>) =
        match settings.TryGetValue(name) with
        | false, _ -> fallback
        | true, value ->
            let isNumber, found = if value.ValueKind = JsonValueKind.Number then value.TryGetDouble() else false, 0.0
            if isNumber && Double.IsFinite(found) && isValid found then found
            else invalidArg name $"'{name}' is not a usable number."

    let private flag name fallback (settings: Dictionary<string, JsonElement>) =
        match settings.TryGetValue(name) with
        | false, _ -> fallback
        | true, value when value.ValueKind = JsonValueKind.True || value.ValueKind = JsonValueKind.False -> value.GetBoolean()
        | _ -> invalidArg name $"'{name}' must be true or false."

    let private word name fallback items (settings: Dictionary<string, JsonElement>) =
        let text =
            match settings.TryGetValue(name) with
            | true, value when value.ValueKind = JsonValueKind.String -> value.GetString()
            | true, _ -> null
            | _ -> fallback
        match find items text with
        | Some value -> value
        | None ->
            let choices = String.Join(", ", items |> List.map fst)
            invalidArg name $"'{name}' must be one of: {choices}."

    let private isAmount value = value >= 0.0 && value <= 1000000.0
    let private isShare value = value >= 0.0 && value <= 1.0
    let private isPositive value = value > 0.0 && value <= 1000000.0
    let private isExplosionType value = value >= 0.0 && value <= 1000.0 && Double.IsInteger value
    let private isBetween value = value > 0.0 && value < 1.0

    let private ammunition = [ for ammo in Mk2Catalog.all -> string ammo, ammo ]
    let private moments = [ for moment in Mk2Catalog.moments -> string moment, moment ]
    let private parts = [ for part in [ DamagePart.Damage; DamagePart.HealthLoss; DamagePart.ArmourLoss; DamagePart.VehicleLoss ] -> string part, part ]

    let private chances: (string * (Dictionary<string, JsonElement> -> Chance)) list =
        [ "Always", fun _ -> Chance.Always
          "Never", fun _ -> Chance.Never
          "NonTracer", fun _ -> Chance.NonTracer
          "FixedQuota", fun settings -> Chance.FixedQuota(number "Rate" 0.5 isShare settings)
          "Weibull",
          fun settings ->
              Chance.Weibull(
                  WeibullIgnition.create
                      (number "Rate" 0.05 isBetween settings)
                      (number "Fairness" 2.0 (fun value -> value >= 1.0 && value <= 10.0) settings)) ]

    let private onPerson = [ Moment.HitPerson ]
    let private onVehicle = [ Moment.HitVehicle; Moment.HitVehicleWeakPoint ]
    let private actions: (string * Moment list * (Dictionary<string, JsonElement> -> StepAction)) list =
        [ "AddDamage", onPerson @ onVehicle, fun settings ->
              StepAction.AddDamage(word "Of" "Damage" parts settings, single (number "Share" 1.0 isAmount settings))
          "PierceArmour", [ Moment.HitPerson; Moment.HitWithoutDamage ], fun settings ->
              StepAction.PierceArmour(
                  single (number "HealthShare" 1.0 isAmount settings),
                  single (number "ArmourShare" 0.2 isAmount settings))
          "KeepDamage", onPerson, fun settings -> StepAction.KeepDamage(single (number "Share" 0.9 isShare settings))
          "Ignite", [ Moment.HitPerson; Moment.HitCover ], fun settings ->
              StepAction.Ignite(number "Seconds" 3.0 isPositive settings, flag "LeavesVehicle" true settings)
          "Explode", [ Moment.HitAnything ], fun settings -> StepAction.Explode(int (number "ExplosionType" 45.0 isExplosionType settings))
          "BlastThrough", [ Moment.HitAnything ], fun settings ->
              StepAction.BlastThrough(
                  single (number "Radius" 3.0 isPositive settings),
                  single (number "DamageShare" 1.0 isPositive settings))
          "Penetrate", [ Moment.HitAnything; Moment.HitVehicle ], fun settings ->
              StepAction.Penetrate(
                  single (number "Radius" 0.5 isPositive settings),
                  single (number "DamageShare" 1.0 isPositive settings),
                  (if settings.ContainsKey "FadeOver" then ValueSome(single (number "FadeOver" 10.0 isPositive settings)) else ValueNone))
          "DamagePart", [ Moment.HitVehicleWeakPoint ], fun settings ->
              StepAction.DamagePart(
                  single (number "Multiplier" 4.0 isPositive settings),
                  single (number "Radius" 0.5 isPositive settings))
          "BurnPart", [ Moment.HitVehicleWeakPoint ], fun settings -> StepAction.BurnPart(single (number "Radius" 0.5 isPositive settings))
          "BurnBody", [ Moment.DiedOnFire ], fun settings -> StepAction.BurnBody(number "Seconds" 5.0 isPositive settings) ]

    let tryAmmo name = find ammunition name

    let private mk2Suffixes = [ "_ARMORPIERCING"; "_EXPLOSIVE"; "_FMJ"; "_HOLLOWPOINT"; "_INCENDIARY"; "_TRACER" ]

    let private readAmmo (name: string) =
        match tryAmmo name with
        | Some ammo -> ammo
        | None when not (isNull name) && name.StartsWith("AMMO_", StringComparison.OrdinalIgnoreCase) ->
            let known = name.ToUpperInvariant()
            if (Hashing.tryJoaat known).IsNone then invalidArg "Ammo" $"'{name}' is not a name of the game."
            if mk2Suffixes |> List.exists (fun suffix -> known.EndsWith(suffix, StringComparison.Ordinal)) then
                invalidArg "Ammo" $"'{known}' is Mk II ammunition, write its short name, such as Explosive."
            Mk2AmmoEffect.GameAmmo known
        | None -> invalidArg "Ammo" "the ammunition is missing or unknown."

    let warn (file: FormulaFile) text = JsonConfigurationIssue(JsonConfigurationSeverity.Warning, $"'{file.Source}': {text}")

    let private isWeaponName (name: string) = name.StartsWith("WEAPON_", StringComparison.OrdinalIgnoreCase)

    let private isMk2Name (name: string) = isWeaponName name && name.EndsWith("_MK2", StringComparison.OrdinalIgnoreCase)

    let private readAction moment (entry: ActionEntry) =
        let name = if isNull entry then "" else entry.Action
        match actions |> List.tryFind (fun (known, _, _) -> not (isNull name) && same known name) with
        | None -> invalidArg "Action" $"the action '{name}' is unknown."
        | Some(known, allowed, build) ->
            let action = if List.contains moment allowed then build entry.Settings else invalidArg "Action" $"'{known}' does nothing when {moment}."
            match action with
            | StepAction.AddDamage(part, _) when (part = DamagePart.VehicleLoss) <> List.contains moment onVehicle ->
                invalidArg "Of" $"'{part}' cannot be used when {moment}."
            | _ -> action

    let private defaultWithin moment =
        match moment with
        | Moment.HitCover -> 5.0
        | _ -> 0.5

    let private readStep (file: FormulaFile) position (entry: StepEntry) =
        try
            if isNull entry then invalidArg "Steps" "it is empty."
            let ammo = readAmmo (if isNull entry.Ammo then file.Ammo else entry.Ammo)
            let moment =
                match find moments entry.When with
                | Some moment -> moment
                | None -> invalidArg "When" $"the moment '{entry.When}' is unknown."
            let chance =
                if isNull entry.Chance then Chance.Always
                else
                    match find chances entry.Chance.Type with
                    | Some build -> build entry.Chance.Settings
                    | None -> invalidArg "Chance" $"the chance '{entry.Chance.Type}' is unknown."
            if ammo.IsGameAmmo && chance.IsNonTracer then invalidArg "Chance" "only Tracer has hidden rounds."
            let isUsable, kind = if ammo.IsGameAmmo then isWeaponName, "weapon" else isMk2Name, "Mk II weapon"
            if ammo.IsGameAmmo && (isNull entry.Weapons || entry.Weapons.Length = 0) then
                invalidArg "Weapons" "ammunition of the game needs the weapons it is fired from."
            let weapons =
                if isNull entry.Weapons then Set.empty
                else
                    entry.Weapons
                    |> Array.map (fun name ->
                        match Hashing.tryJoaat name with
                        | Some hash when isUsable name -> hash
                        | _ -> invalidArg "Weapons" $"'{name}' is not a {kind}.")
                    |> Set
            let within = if entry.Within.HasValue then entry.Within.Value else defaultWithin moment
            if not (Double.IsFinite within && isPositive within) then invalidArg "Within" "'Within' is not a usable distance."
            if isNull entry.Do || entry.Do.Length = 0 then invalidArg "Do" "it does nothing."
            Ok
                { Index = 0
                  Ammo = ammo
                  Moment = moment
                  Chance = chance
                  Weapons = weapons
                  Within = single within
                  Actions = entry.Do |> Array.map (readAction moment) |> Array.toList }
        with :? ArgumentException as problem ->
            Error(warn file $"step {position + 1} is not used: {problem.Message}")

    let readSteps (file: FormulaFile) =
        let results = (if isNull file.Steps then [||] else file.Steps) |> Array.mapi (readStep file) |> Array.toList
        results |> List.choose (function Ok step -> Some step | Error _ -> None),
        results |> List.choose (function Error issue -> Some issue | Ok _ -> None)

    let readCadence (file: FormulaFile) =
        let results =
            [ for entry in (if isNull file.Cadence then [||] else file.Cadence) do
                  match (if isNull entry then None else Hashing.tryJoaat entry.Weapon) with
                  | Some hash when entry.Every >= 1 && entry.First >= 1 ->
                      Ok(hash, { FirstTracerShot = entry.First; RepeatInterval = entry.Every })
                  | _ -> Error(warn file "a cadence needs a weapon, First of at least 1 and Every of at least 1, it is not used.") ]
        results |> List.choose (function Ok item -> Some item | Error _ -> None) |> Map,
        results |> List.choose (function Error issue -> Some issue | Ok _ -> None)

    let readAddon (file: FormulaFile) =
        if not file.Enabled then [], []
        else
            let steps, issues = readSteps file
            steps,
            [ if isNull file.Steps then warn file "it has no Steps, an addon in the old form is not used."
              if not (isNull file.Cadence) then warn file "an addon cannot override Cadence, it is not used."
              yield! issues ]

    [<Sealed>]
    type private FolderModule() =
        interface IJsonConfigurationModule<FormulaFile> with
            member _.DataType = "WorkingMk2AmmoForNPC.Files"
            member _.CreateDefault() = FormulaFile()
            member _.Merge(current, incoming) = FormulaFile(Files = current.Files @ [ incoming ])
            member _.Validate(_value) = [||]

    let loadFolderAsync (directory: string) policy options (cancellationToken: CancellationToken) =
        task {
            let! loaded =
                StandardJsonConfiguration.LoadAsync<FormulaFile>(
                    JsonAddonLayout(directory),
                    FolderModule(),
                    JsonContract<FormulaFile>(Options = options),
                    policy,
                    cancellationToken)
            return loaded.Value.Files, List.ofSeq loaded.Issues
        }