namespace WorkingMk2AmmoForNPC.Source

open System
open System.Collections.Generic

[<RequireQualifiedAccess>]
module internal OriginalComponentCatalog =
    let bindings : OriginalComponentBinding array =
        [|
            { ComponentName = "COMPONENT_HEAVYSNIPER_MK2_CLIP_EXPLOSIVE"; Effect = Mk2AmmoEffect.Explosive }
            { ComponentName = "COMPONENT_PUMPSHOTGUN_MK2_CLIP_EXPLOSIVE"; Effect = Mk2AmmoEffect.Explosive }
            { ComponentName = "COMPONENT_PISTOL_MK2_CLIP_HOLLOWPOINT"; Effect = Mk2AmmoEffect.HollowPoint }
            { ComponentName = "COMPONENT_SNSPISTOL_MK2_CLIP_HOLLOWPOINT"; Effect = Mk2AmmoEffect.HollowPoint }
            { ComponentName = "COMPONENT_REVOLVER_MK2_CLIP_HOLLOWPOINT"; Effect = Mk2AmmoEffect.HollowPoint }
            { ComponentName = "COMPONENT_PUMPSHOTGUN_MK2_CLIP_HOLLOWPOINT"; Effect = Mk2AmmoEffect.HollowPoint }
            { ComponentName = "COMPONENT_SMG_MK2_CLIP_HOLLOWPOINT"; Effect = Mk2AmmoEffect.HollowPoint }
            { ComponentName = "COMPONENT_ASSAULTRIFLE_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_CARBINERIFLE_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_SPECIALCARBINE_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_BULLPUPRIFLE_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_HEAVYSNIPER_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_MARKSMANRIFLE_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_PUMPSHOTGUN_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_COMBATMG_MK2_CLIP_ARMORPIERCING"; Effect = Mk2AmmoEffect.ArmorPiercing }
            { ComponentName = "COMPONENT_ASSAULTRIFLE_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_CARBINERIFLE_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_SPECIALCARBINE_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_BULLPUPRIFLE_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_COMBATMG_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_HEAVYSNIPER_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_MARKSMANRIFLE_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_PISTOL_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_PUMPSHOTGUN_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_REVOLVER_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_SMG_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_SNSPISTOL_MK2_CLIP_INCENDIARY"; Effect = Mk2AmmoEffect.Incendiary }
            { ComponentName = "COMPONENT_ASSAULTRIFLE_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_CARBINERIFLE_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_SPECIALCARBINE_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_BULLPUPRIFLE_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_COMBATMG_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_HEAVYSNIPER_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_MARKSMANRIFLE_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_PISTOL_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_REVOLVER_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_SMG_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_SNSPISTOL_MK2_CLIP_FMJ"; Effect = Mk2AmmoEffect.FullMetalJacket }
            { ComponentName = "COMPONENT_PISTOL_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_SNSPISTOL_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_REVOLVER_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_SMG_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_ASSAULTRIFLE_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_CARBINERIFLE_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_SPECIALCARBINE_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_BULLPUPRIFLE_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_MARKSMANRIFLE_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
            { ComponentName = "COMPONENT_COMBATMG_MK2_CLIP_TRACER"; Effect = Mk2AmmoEffect.Tracer }
        |]

[<RequireQualifiedAccess>]
module internal RuleCatalog =
    let private createRule componentName componentHash effect =
        { ComponentName = componentName
          ComponentHash = componentHash
          Effect = effect }

    let private rules =
        let values = ResizeArray<ComponentRule>()
        let seenComponents = HashSet<uint32>()

        for original in OriginalComponentCatalog.bindings do
            match Hashing.tryJoaat original.ComponentName with
            | Some componentHash when seenComponents.Add(componentHash) ->
                values.Add(
                    createRule
                        original.ComponentName
                        componentHash
                        original.Effect)
            | _ -> ()

        values.ToArray()

    let private tryWeaponHashFromComponentName (componentName: string) =
        let prefix = "COMPONENT_"
        let marker = "_CLIP_"
        if not (componentName.StartsWith(prefix, StringComparison.Ordinal)) then
            None
        else
            let startIndex = prefix.Length
            let markerIndex = componentName.IndexOf(marker, startIndex, StringComparison.Ordinal)
            if markerIndex <= startIndex then
                None
            else
                let weaponName =
                    "WEAPON_" + componentName.Substring(startIndex, markerIndex - startIndex)
                Hashing.tryJoaat weaponName

    let private rulesByWeapon =
        let grouped = Dictionary<uint32, ResizeArray<ComponentRule>>()
        for rule in rules do
            match tryWeaponHashFromComponentName rule.ComponentName with
            | Some weaponHash ->
                let bucket =
                    match grouped.TryGetValue(weaponHash) with
                    | true, value -> value
                    | _ ->
                        let value = ResizeArray<ComponentRule>()
                        grouped.Add(weaponHash, value)
                        value
                bucket.Add(rule)
            | None -> ()

        let indexed = Dictionary<uint32, ComponentRule array>()
        for pair in grouped do
            indexed.Add(pair.Key, pair.Value.ToArray())
        indexed

    let tryGetCandidates (weaponHash: uint32) =
        if weaponHash = 0u then
            None
        else
            match rulesByWeapon.TryGetValue(weaponHash) with
            | true, candidates -> Some candidates
            | _ -> None

[<Sealed>]
type internal DeclaredAmmo(steps: FormulaStep array) =
    let pairs =
        [ for step in steps do
              match step.Ammo with
              | Mk2AmmoEffect.GameAmmo name -> for weapon in step.Weapons do weapon, (Hashing.joaat name, step.Ammo)
              | _ -> () ]
    let byWeapon = pairs |> List.groupBy fst |> List.map (fun (weapon, found) -> weapon, found |> List.map snd |> Map) |> Map

    member _.All = pairs |> List.map (snd >> snd) |> List.distinct

    member _.Explosive =
        [ for step in steps do
              match step.Ammo with
              | Mk2AmmoEffect.GameAmmo name when step.Actions |> List.exists _.IsExplode ->
                  for weapon in step.Weapons do struct (weapon, Hashing.joaat name)
              | _ -> () ]
        |> List.distinct

    member _.Has(weapon: uint32) = byWeapon.ContainsKey(weapon)

    member _.TryResolve(weapon: uint32, readAmmoType: unit -> uint32) =
        match Map.tryFind weapon byWeapon with
        | None -> None
        | Some known ->
            Map.tryFind (readAmmoType ()) known
            |> Option.map (fun ammo -> { ComponentName = string ammo; ComponentHash = 0u; Effect = ammo })