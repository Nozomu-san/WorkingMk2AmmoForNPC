namespace WorkingMk2AmmoForNPC.Source

open System
open System.Numerics
open StandardGameOperations.Source

[<RequireQualifiedAccess>]
module internal BoneTag =
    [<Literal>]
    let Head = 0x796Eus

[<Sealed>]
type internal GameAccess(game: IStandardGameOperations) =
    do ArgumentNullException.ThrowIfNull(game)

    member _.IsValidPed(ped: Ped) = game.Entities.IsValid(ped)
    member _.IsValidVehicle(vehicle: Vehicle) = game.Entities.IsValid(vehicle)
    member _.IsHuman(ped: Ped) = game.Peds.IsHuman(ped)
    member _.IsDead(ped: Ped) = game.Peds.IsDead(ped)
    member _.IsPedInCover(ped: Ped) = game.Peds.IsInCover(ped)
    member _.ReadPedVitals(ped: Ped) = game.Peds.ReadVitals(ped)
    member _.SetPedArmour(ped: Ped, amount: int) = game.Damage.SetPedArmour(ped, amount)
    member _.SetPedHealth(ped: Ped, amount: int) = game.Damage.SetPedHealth(ped, amount)
    member _.IsReloading(ped: Ped) = game.Peds.IsReloading(ped)
    member _.GetPosition(ped: Ped) = game.Entities.GetPosition(ped)

    member _.GetSelectedWeapon(ped: Ped) = game.Weapons.GetSelectedWeapon(ped)
    member _.GetAmmoType(ped: Ped, weaponHash: uint32) = game.Weapons.GetAmmoType(ped, weaponHash)
    member _.DeclareExplosive(weaponHash: uint32, ammoType: uint32) = game.Weapons.DeclareExplosive(weaponHash, ammoType)
    member _.GetPlayerPed() = game.Peds.GetPlayerPed()

    member _.ApplyDamage(ped: Ped, amount: int) = game.Damage.ApplyPedHealthDamage(ped, amount)

    member _.IsNpcShooter(ped: Ped) =
        let player = game.Peds.GetPlayerPed()
        ped.Value <> 0 &&
        ped.Value <> player.Value &&
        game.Peds.IsLivingHuman(ped)

    member _.IsOnFire(ped: Ped) = game.Peds.IsOnFire(ped)
    member _.StartFire(ped: Ped) = game.Peds.StartFire(ped)
    member _.StopFire(ped: Ped) = game.Peds.StopFire(ped)
    member _.JumpOut(ped: Ped) = game.Peds.RequestJumpOut(ped)
    member _.IsInVehicle(ped: Ped) = game.Peds.GetCurrentVehicle(ped).Value <> 0
    member _.CanReceiveSyntheticDamage(ped: Ped) =
        game.Peds.CanReceiveSyntheticDamage(ped)

    member _.HasComponent(ped: Ped, weaponHash: uint32, componentHash: uint32) =
        game.Weapons.HasComponent(ped, weaponHash, componentHash)

    member _.IsComponentActive(ped: Ped, weaponHash: uint32, componentHash: uint32) =
        game.Weapons.IsComponentActive(ped, weaponHash, componentHash)

    member _.TryGetAmmoInClip(ped: Ped, weaponHash: uint32) =
        let mutable ammo = 0
        if game.Weapons.TryGetAmmoInClip(ped, weaponHash, &ammo) then
            Some ammo
        else
            None

    member _.GetMaxAmmoInClip(ped: Ped, weaponHash: uint32) =
        game.Weapons.GetMaxAmmoInClip(ped, weaponHash)

    member _.TryGetLastImpact(ped: Ped) =
        let mutable position = Vector3.Zero
        if game.Weapons.TryGetLastImpact(ped, &position) then
            Some position
        else
            None

    member _.TryGetWeaponDamage(
        weaponHash: uint32,
        componentHash: uint32) =
        let mutable damage = 0.0f
        if game.Weapons.TryGetDamage(
               weaponHash,
               &damage,
               componentHash) then
            Some damage
        else
            None

    member _.TryFindOpponent(shooter: Ped) =
        let mutable engagement = Unchecked.defaultof<CombatEngagement>
        if game.Combat.TryResolveEngagement(shooter, &engagement) then Some engagement.Victim else None

    member _.AddOwnedExplosion(
        shooter: Ped,
        position: Vector3,
        explosionType: int) =
        game.Damage.AddOwnedExplosion(shooter, position, explosionType)

    member _.TryReadDamageBone(ped: Ped) =
        let mutable bone = 0us
        if game.Peds.TryConsumeLastDamageBone(ped, &bone) then bone else 0us

    member _.TryGetHeadPosition(ped: Ped) =
        let mutable position = Vector3.Zero
        if game.Ballistics.TryGetPedBonePosition(ped, BoneTag.Head, &position) then Some position else None

    member _.GetChestPosition(ped: Ped) = game.Peds.GetChestPosition(ped)

    member _.TryGetGunPosition(ped: Ped) =
        let mutable position = Vector3.Zero
        if game.Ballistics.TryGetGunPosition(ped, &position) then Some position else None

    member _.TryGetWeaponRange(ped: Ped) =
        let mutable range = 0.0f
        if game.Weapons.TryGetCurrentMaximumRange(ped, &range) then Some range else None

    member _.IsPathBlocked(first: Vector3, last: Vector3, vehiclesBlock: bool) = game.Ballistics.IsPathBlocked(first, last, vehiclesBlock)

    member _.FindPeopleNear(shooter: Ped, position: Vector3, radius: single) =
        let everybody = game.Peds.GetAllPeds()
        let people = if everybody.IsEmpty then game.Peds.GetNearbyPeds(shooter, 16) else everybody.ToArray()
        people
        |> Array.filter (fun person ->
            person.Value <> shooter.Value &&
            game.Peds.IsLivingHuman(person) &&
            Vector3.Distance(game.Peds.GetChestPosition(person), position) <= radius)

    member _.FindBodiesOnPath(first: Vector3, last: Vector3) = game.Ballistics.FindBodiesOnPath(first, last)
    member _.GetOccupants(vehicle: Vehicle) = game.Vehicles.GetOccupants(vehicle)

    member _.FireThrough(shooter: Ped, position: Vector3, weaponHash: uint32, damage: int) =
        game.Ballistics.TryShootSyntheticBulletThroughPosition(shooter, position, weaponHash, damage)

    member _.GetVehicleTopology(vehicle: Vehicle) = game.Vehicles.GetHealthTopology(vehicle)

    member _.TryGetVehiclePart(vehicle: Vehicle, channel: VehicleHealthChannels) =
        let mutable position = Vector3.Zero
        if game.Vehicles.TryGetHealthAnchor(vehicle, channel, &position) then Some position else None

    member _.IsBelowMiddle(vehicle: Vehicle, position: Vector3) =
        let mutable local = Vector3.Zero
        game.Ballistics.TryGetVehicleLocalPosition(vehicle, position, &local) && local.Z < 0.0f

    member _.ReadVehicleHealth(vehicle: Vehicle) =
        let topology = game.Vehicles.GetHealthTopology(vehicle)
        [ for channel in Enum.GetValues<VehicleHealthChannels>() do
              let mutable value = 0.0f
              if channel <> VehicleHealthChannels.None && topology.Has(channel) && game.Vehicles.TryGetHealth(vehicle, channel, &value) then
                  channel, value ]
        |> Map

    member _.TryReduceVehicleHealth(vehicle: Vehicle, channel: VehicleHealthChannels, change: single -> single) =
        let mutable current = 0.0f
        let lowest =
            match channel with
            | VehicleHealthChannels.Engine
            | VehicleHealthChannels.PetrolTank -> -999.0f
            | _ -> 0.0f
        if game.Vehicles.TryGetHealth(vehicle, channel, &current) then
            let wanted = max (min lowest current) (min current (change current))
            if wanted < current && game.Vehicles.TrySetHealth(vehicle, channel, wanted) then Some(current - wanted) else None
        else None