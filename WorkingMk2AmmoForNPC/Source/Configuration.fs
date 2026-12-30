namespace WorkingMk2AmmoForNPC.Source

open System
open System.Collections.Generic
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Tasks
open CommunityScriptHookVDotNetCore.Source
open StandardJsonConfiguration.Source

[<AllowNullLiteral; Sealed>]
type internal Mk2UserConfiguration() =
    [<JsonInclude>] member val LogEnabled = true with get, set

type internal Mk2EffectiveConfiguration =
    { LogEnabled: bool
      Steps: FormulaStep array
      Cadence: Map<uint32, TracerCadence> }

[<NoComparison>]
type internal Mk2ConfigurationLoadResult =
    { Configuration: Mk2EffectiveConfiguration
      Issues: JsonConfigurationIssue array }

[<RequireQualifiedAccess>]
module internal OriginalFormulas =
    let text ammo =
        match ammo with
        | Mk2AmmoEffect.HollowPoint ->
            """{
  "Type": "Formula", "Ammo": "HollowPoint", "Enabled": true,
  "Steps": [ { "When": "HitPerson", "Do": [ { "Action": "AddDamage", "Of": "HealthLoss", "Share": 1.0 } ] } ]
}"""
        | Mk2AmmoEffect.ArmorPiercing ->
            """{
  "Type": "Formula", "Ammo": "ArmorPiercing", "Enabled": true,
  "Steps": [
    { "When": "HitPerson", "Do": [ { "Action": "PierceArmour", "HealthShare": 1.0, "ArmourShare": 0.2 } ] },
    { "When": "HitWithoutDamage", "Do": [ { "Action": "PierceArmour", "HealthShare": 1.0 } ] }
  ]
}"""
        | Mk2AmmoEffect.FullMetalJacket ->
            """{
  "Type": "Formula", "Ammo": "FullMetalJacket", "Enabled": true,
  "Steps": [ { "When": "HitVehicle", "Do": [ { "Action": "Penetrate", "Radius": 0.5, "DamageShare": 1.0 } ] } ]
}"""
        | Mk2AmmoEffect.Explosive ->
            """{
  "Type": "Formula", "Ammo": "Explosive", "Enabled": true,
  "Steps": [
    { "Weapons": [ "WEAPON_HEAVYSNIPER_MK2" ], "When": "HitAnything", "Do": [ { "Action": "Explode", "ExplosionType": 45 } ] },
    { "Weapons": [ "WEAPON_PUMPSHOTGUN_MK2" ], "When": "HitAnything", "Do": [ { "Action": "Explode", "ExplosionType": 61 } ] }
  ]
}"""
        | Mk2AmmoEffect.Incendiary ->
            """{
  "Type": "Formula", "Ammo": "Incendiary", "Enabled": true,
  "Steps": [
    { "When": "HitPerson",
      "Chance": { "Type": "Weibull", "Rate": 0.05, "Fairness": 2.0 },
      "Do": [ { "Action": "Ignite", "Seconds": 3.0, "LeavesVehicle": true }, { "Action": "KeepDamage", "Share": 0.9 } ] },
    { "When": "HitVehicleWeakPoint", "Do": [ { "Action": "DamagePart", "Multiplier": 4.0, "Radius": 0.5 } ] },
    { "When": "HitVehicleWeakPoint",
      "Chance": { "Type": "Weibull", "Rate": 0.05, "Fairness": 2.0 },
      "Do": [ { "Action": "BurnPart", "Radius": 0.5 } ] },
    { "When": "DiedOnFire", "Do": [ { "Action": "BurnBody", "Seconds": 5.0 } ] }
  ]
}"""
        | Mk2AmmoEffect.Tracer ->
            """{
  "Type": "Formula", "Ammo": "Tracer", "Enabled": true,
  "Cadence": [
    { "Weapon": "WEAPON_PISTOL_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_SNSPISTOL_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_SMG_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_ASSAULTRIFLE_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_CARBINERIFLE_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_SPECIALCARBINE_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_BULLPUPRIFLE_MK2", "First": 1, "Every": 3 },
    { "Weapon": "WEAPON_MARKSMANRIFLE_MK2", "First": 3, "Every": 3 },
    { "Weapon": "WEAPON_COMBATMG_MK2", "First": 1, "Every": 5 },
    { "Weapon": "WEAPON_REVOLVER_MK2", "First": 1, "Every": 1 }
  ],
  "Steps": []
}"""
        | Mk2AmmoEffect.GameAmmo name -> invalidOp $"{name} has no original formula."

[<RequireQualifiedAccess>]
module internal Configuration =
    [<Literal>]
    let private ModName = "WorkingMk2AmmoForNPC"

    let private policy writeBack =
        JsonConfigurationPolicy(
            RecursiveAddons = false,
            PrimaryWriteBack = writeBack,
            StartWithDefault = true,
            MissingProvider = JsonProviderFailureMode.Skip,
            InvalidProvider = JsonProviderFailureMode.Skip,
            UnavailableProvider = JsonProviderFailureMode.Skip,
            MaximumConcurrentFiles = 4,
            FileTimeout = TimeSpan.FromSeconds 5.0,
            MaximumFileBytes = 4L * 1024L * 1024L)

    let private options =
        JsonSerializerOptions(
            JsonSerializerDefaults.General,
            AllowTrailingCommas = true,
            ReadCommentHandling = JsonCommentHandling.Skip,
            WriteIndented = true,
            UnmappedMemberHandling = JsonUnmappedMemberHandling.Skip,
            DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull)

    let private loadFileAsync<'file when 'file: not struct> path (createDefault: unit -> 'file) unavailable (cancellationToken: CancellationToken) =
        StandardJsonConfiguration.LoadAsync<'file>(
            JsonConfigurationLayout(path),
            { new IJsonConfigurationModule<'file> with
                member _.DataType = ModName
                member _.CreateDefault() = createDefault ()
                member _.Merge(_current, incoming) = incoming
                member _.Validate(_value) = [||] },
            JsonContract<'file>(Options = options, UnavailableKeys = HashSet<string>(unavailable: string list)),
            policy PrimaryWriteBackMode.Normalize,
            cancellationToken)

    let private createOriginal ammo source =
        let file = JsonSerializer.Deserialize<FormulaFile>(OriginalFormulas.text ammo, options)
        file.Source <- source
        file

    let private isFor ammo (file: FormulaFile) = Addons.tryAmmo file.Ammo = Some ammo

    let private keepTracerAsync directory (files: FormulaFile list) (cancellationToken: CancellationToken) =
        task {
            let ammo = Mk2AmmoEffect.Tracer
            let path = Path.Combine(directory, $"{ammo}.json")
            let isHere (file: FormulaFile) = file.Source.Equals(path, StringComparison.OrdinalIgnoreCase)
            let original = createOriginal ammo path
            let others = [ for file in files do if file.Is "Formula" && isFor ammo file && not (isHere file) then Addons.warn file $"{ammo} is read-only, only an Addon or a Replacement can change it." ]
            if files |> List.exists (fun file -> isHere file && (file.Is "Addon" || file.Is "Replacement")) then return original, others
            else
                try
                    let text = JsonSerializer.Serialize(original, options)
                    let plain (value: string) = value.Replace("\r", "").Trim()
                    let exists = File.Exists path
                    let! known = if exists then File.ReadAllTextAsync(path, cancellationToken) else Task.FromResult ""
                    if plain known = plain text then return original, others
                    else
                        Directory.CreateDirectory(directory) |> ignore
                        do! File.WriteAllTextAsync(path, text, cancellationToken)
                        return original, (if exists then [ Addons.warn original "it is read-only, the original content is back." ] else []) @ others
                with
                | :? IOException
                | :? UnauthorizedAccessException as problem -> return original, Addons.warn original problem.Message :: others
        }

    let private loadFormulaAsync directory (files: FormulaFile list) ammo (cancellationToken: CancellationToken) =
        task {
            let path = Path.Combine(directory, $"{ammo}.json")
            let known = files |> List.filter (fun file -> file.Is "Formula" && isFor ammo file)
            let isTaken = files |> List.exists (fun file -> not (file.Is "Formula") && file.Source.Equals(path, StringComparison.OrdinalIgnoreCase) && file.Type <> "")
            match known with
            | _ :: _ :: _ ->
                return createOriginal ammo path, [ for file in known -> Addons.warn file $"there can be only one Formula for {ammo}, the original one is used." ]
            | [] when isTaken -> return createOriginal ammo path, []
            | _ ->
                let source = match known with | [ only ] -> only.Source | _ -> path
                let! loaded = loadFileAsync source (fun () -> createOriginal ammo source) [] cancellationToken
                loaded.Value.Source <- source
                return loaded.Value, List.ofSeq loaded.Issues
        }

    let private combine (files: FormulaFile list) ammo (formula: FormulaFile) =
        let replacements = files |> List.filter (fun file -> file.Is "Replacement" && file.Enabled && isFor ammo file)
        let source, issues =
            match replacements with
            | [ only ] -> Some only, []
            | [] -> (if formula.Enabled then Some formula else None), []
            | _ ->
                (if formula.Enabled then Some formula else None),
                [ for file in replacements -> Addons.warn file $"there can be only one Replacement for {ammo}, none of them is used." ]
        let steps, problems = match source with | Some file -> Addons.readSteps file | None -> [], []
        steps |> List.map (fun step -> { step with Ammo = ammo }), issues @ problems

    let loadAsync
        (scriptsDirectory: string)
        (cancellationToken: CancellationToken) =
        task {
            ArgumentException.ThrowIfNullOrWhiteSpace(scriptsDirectory)
            let root = Path.GetFullPath(scriptsDirectory)
            let directory = Path.Combine(root, ModName)
            let! main =
                loadFileAsync
                    (directory + ".json")
                    Mk2UserConfiguration
                    (if RuntimeFileLog.IsAvailable then [] else [ "LogEnabled" ])
                    cancellationToken
            let! files, folderIssues = Addons.loadFolderAsync directory (policy PrimaryWriteBackMode.Never) options cancellationToken
            let steps = ResizeArray<FormulaStep>()
            let issues = ResizeArray<JsonConfigurationIssue>(main.Issues)
            let mutable cadence = Map.empty
            for ammo in Mk2Catalog.all do
                let! formula, loadIssues =
                    if ammo = Mk2AmmoEffect.Tracer then keepTracerAsync directory files cancellationToken
                    else loadFormulaAsync directory files ammo cancellationToken
                let found, problems = combine files ammo formula
                steps.AddRange found
                issues.AddRange loadIssues
                issues.AddRange problems
                if ammo = Mk2AmmoEffect.Tracer then
                    let known, wrong = Addons.readCadence formula
                    cadence <- known
                    issues.AddRange wrong
            for file in files do
                if file.Is "Addon" then
                    let found, problems = Addons.readAddon file
                    steps.AddRange found
                    issues.AddRange problems
                elif file.Is "Replacement" && (Addons.tryAmmo file.Ammo).IsNone then
                    issues.Add(Addons.warn file "a Replacement needs a known Ammo, it is not used.")
                elif not (file.Is "Formula" || file.Is "Replacement" || String.IsNullOrEmpty file.Type) then
                    issues.Add(Addons.warn file "Type must be Formula, Addon or Replacement, the file is not used.")
            for issue in folderIssues do
                if not (issues.Contains issue) then issues.Add issue
            return
                { Configuration =
                      { LogEnabled = main.Value.LogEnabled
                        Steps = steps |> Seq.mapi (fun index step -> { step with Index = index }) |> Seq.toArray
                        Cadence = cadence }
                  Issues = issues.ToArray() }
        }