namespace WorkingMk2AmmoForNPC.Source

open System
open System.IO
open System.Threading.Tasks
open CommunityScriptHookVDotNetCore.Source
open LowLevelEvents.Source
open StandardGameOperations.Source
open StandardJsonConfiguration.Source

[<Sealed>]
type WorkingMk2AmmoForNPCScript() =
    inherit Script4()

    let mutable runtime : Mk2Runtime option = None
    let mutable diagnosticLog : RuntimeFileLog option = None
    let mutable lastActivity = 0UL
    let mutable nextDiagnosticAt = TimeSpan.Zero
    let mutable command : IDisposable option = None
    let mutable now = TimeSpan.Zero
    let mutable offered = false
    let mutable services: IScriptServices option = None

    let offerCommand (value: Mk2Runtime) (source: IScriptServices) =
        match source.TryGet<IRuntimeCommands>() with
        | true, console ->
            let apply =
                Func<Ped, Mk2Ammo, Nullable<int>, string>(fun victim ammo damage ->
                    value.ApplyAmmo(victim, ammo, (if damage.HasValue then damage.Value else 25), now))
            command <- Some(console.Register(RuntimeCommand.Create("ApplyMk2Ammo", "one hit of this ammunition, damage 25 unless given.", apply)))
        | _ -> ()

    let flushDiagnostic (value: Mk2Runtime) force =
        match diagnosticLog with
        | None -> ()
        | Some logger ->
            if force || value.ActivityCount <> lastActivity then
                logger.Publish(RuntimeFileLogLevel.Information, value.CreateDiagnosticPayload()) |> ignore
                lastActivity <- value.ActivityCount

    override _.OnStartAsync(context: ScriptStartContext) : Task =
        task {
            services <- Some context.Services
            let gameOperations =
                context.Services.GetRequired<IStandardGameOperations>()
            let lowLevelEvents =
                context.Services.GetRequired<ILowLevelEventStream>()
            let timeline =
                context.Services.GetRequired<IShotTimeline>()
            let environment =
                context.Services.GetRequired<IScriptEnvironment>()
            let runtimeDiagnostics =
                context.Services.GetRequired<IRuntimeDiagnosticSink>()

            let! loaded =
                Configuration.loadAsync
                    environment.ScriptsDirectory
                    context.CancellationToken

            let path = Path.Combine(Path.GetFullPath(environment.ScriptsDirectory), "WorkingMk2AmmoForNPC.log")
            let logger = if loaded.Configuration.LogEnabled then Some (RuntimeFileLog.Open("WorkingMk2AmmoForNPC", path, true)) else None
            diagnosticLog <- logger
            for issue in loaded.Issues do
                logger |> Option.iter (fun file -> file.Publish(RuntimeFileLogLevel.Warning, issue.Message) |> ignore)
                match issue.Severity with
                | JsonConfigurationSeverity.Warning ->
                    runtimeDiagnostics.Warning(
                        "WorkingMk2AmmoForNPC",
                        issue.Message,
                        "Configuration")
                | JsonConfigurationSeverity.Error ->
                    runtimeDiagnostics.Error(
                        "WorkingMk2AmmoForNPC",
                        issue.Message,
                        "Configuration")
                | _ -> ()

            lastActivity <- UInt64.MaxValue
            nextDiagnosticAt <- TimeSpan.Zero
            runtime <-
                Some (
                    Mk2Runtime(
                        GameAccess(gameOperations),
                        loaded.Configuration,
                        lowLevelEvents,
                        timeline))
        } :> Task

    override _.OnTick(context: ScriptTickContext) =
        match runtime with
        | Some value ->
            now <- context.ElapsedTime
            if not offered then
                offered <- true
                try services |> Option.iter (offerCommand value)
                with :? InvalidOperationException as problem ->
                    diagnosticLog |> Option.iter (fun file -> file.Publish(RuntimeFileLogLevel.Warning, problem.Message) |> ignore)
            value.Advance(now)
            if context.ElapsedTime >= nextDiagnosticAt then
                flushDiagnostic value false
                nextDiagnosticAt <- context.ElapsedTime + TimeSpan.FromSeconds(1.0)
        | None -> ()

    override _.OnStopAsync(_context: ScriptStopContext) : Task =
        command |> Option.iter (fun value -> value.Dispose())
        command <- None
        offered <- false
        match runtime with
        | Some value ->
            flushDiagnostic value true
            value.Stop()
        | None -> ()
        runtime <- None
        diagnosticLog |> Option.iter (fun logger -> logger.Dispose())
        diagnosticLog <- None
        Task.CompletedTask