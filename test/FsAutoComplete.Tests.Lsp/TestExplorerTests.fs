module FsAutoComplete.Tests.TestExplorer

open Expecto
open Helpers
open System.IO
open FsAutoComplete.LspHelpers
open System.Threading
open Helpers.Expecto.ShadowedTimeouts
open FsAutoComplete.Tests.Lsp.Helpers

module TestRunResult =
  open Ionide.LanguageServerProtocol.JsonRpc

  let tryUnwrapTestRunResult (res: LspResult<PlainNotification option>) =
    match res with
    | Ok plainNotification ->
      plainNotification
      |> Option.get
      |> _.Content
      |> FsAutoComplete.JsonSerializer.readJson<
        FsAutoComplete.CommandResponse.ResponseMsg<FsAutoComplete.TestServer.TestResult list>
          >
      |> _.Data
    | Error err -> failwith $"TestRunTests returned error: {err.Message}"

  /// Compares the outcome of each test. On a mismatch, the message shows what each test reported, so that a CI log
  /// says why a test did not pass.
  let expectOutcomes (expected: (string * FsAutoComplete.TestServer.TestOutcome) list) results =
    let actual =
      results
      |> List.map (fun (tr: FsAutoComplete.TestServer.TestResult) -> tr.TestItem.FullName, tr.Outcome)

    let reported =
      results
      |> List.map (fun (tr: FsAutoComplete.TestServer.TestResult) ->
        let show = Option.defaultValue "-"

        $"{tr.TestItem.FullName}: {tr.Outcome}\n  error: {show tr.ErrorMessage}\n  stack trace: {show tr.ErrorStackTrace}\n  output: {show tr.AdditionalOutput}")
      |> String.concat "\n"

    Expect.equal (set actual) (set expected) $"What the tests reported:\n{reported}"

module TestDiscoveryResult =
  open Ionide.LanguageServerProtocol.JsonRpc

  let tryUnwrapTestDiscoveryResult (res: LspResult<PlainNotification option>) =
    match res with
    | Ok plainNotification ->
      plainNotification
      |> Option.get
      |> _.Content
      |> FsAutoComplete.JsonSerializer.readJson<
        FsAutoComplete.CommandResponse.ResponseMsg<FsAutoComplete.TestServer.TestItem list>
          >
      |> _.Data
    | Error err -> failwith $"TestDiscoverTests returned error: {err.Message}"

module ExpectedTests =
  let VSTestXUnitRunResults =
    [
      "Tests.My test", FsAutoComplete.TestServer.TestOutcome.Passed
      "Tests.Fails", FsAutoComplete.TestServer.TestOutcome.Failed
      "Tests.Skipped", FsAutoComplete.TestServer.TestOutcome.Skipped
      "Tests.Exception", FsAutoComplete.TestServer.TestOutcome.Failed
      "Tests+Nested.Test 1", FsAutoComplete.TestServer.TestOutcome.Passed
      "Tests+Nested.Test 2", FsAutoComplete.TestServer.TestOutcome.Passed
      "Tests.Expects environment variable", FsAutoComplete.TestServer.TestOutcome.Failed
    ]

  let VSTestXunitTests =
    [ "Tests.My test", FsAutoComplete.TestServer.TestOutcome.Passed ]

module Workspace =

  let build workspaceRoot =
    let dir = DirectoryInfo workspaceRoot

    if not dir.Exists then
      failwith $"Target workspace doesn't exist: {workspaceRoot}"

    let projects = dir.GetFiles("*.?sproj", SearchOption.AllDirectories)

    for project in projects do
      let buildResult = DotnetCli.build project.FullName

      Expect.equal
        buildResult.ExitCode
        0
        $"Workspace build failed with:\n{buildResult.StdOut}\n{buildResult.StdErr}\nProject: {project.FullName}"

let tests createServer =
  let initializeServer workspaceRoot =
    async {
      let! (server, event) = serverInitialize workspaceRoot defaultConfigDto createServer
      do! waitForWorkspaceFinishedParsing event

      return (server, event)
    }
    |> Async.Cache

  testSequenced
  <| testList
    "TestExplorerTests"
    [
      testList
        "DiscoverTests"
        [
          testCaseAsync "it should error if the workspace hasn't been built"
          <| async {
            let workspaceRoot =
              Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects", "VSTest.XUnit.RunResults")

            let! server, _ = initializeServer workspaceRoot
            use server = server

            let! res = server.TestDiscoverTests()

            Expect.isError res ""
          }
          testCaseAsync "it should discover tests in all projects"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects")

            let! server, _ = initializeServer workspaceRoot
            use server = server

            Workspace.build workspaceRoot

            let! res = server.TestDiscoverTests()

            let expected =
              [ ExpectedTests.VSTestXUnitRunResults; ExpectedTests.VSTestXunitTests ]
              |> List.concat
              |> List.map (fun (testName, _) -> testName)

            let actual =
              res
              |> TestDiscoveryResult.tryUnwrapTestDiscoveryResult
              |> List.filter _.IsLeaf
              |> List.map _.FullName

            Expect.equal (set actual) (set expected) ""
          }
          testCaseAsync "it should return grouping nodes linked to their children"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects")

            let! server, _ = initializeServer workspaceRoot
            use server = server

            Workspace.build workspaceRoot

            let! res = server.TestDiscoverTests()
            let discovered = res |> TestDiscoveryResult.tryUnwrapTestDiscoveryResult

            let nested =
              discovered
              |> List.find (fun t -> t.FullName = "Tests+Nested.Test 1" && t.IsLeaf)

            let parent =
              discovered
              |> List.tryFind (fun t -> Some t.Id = nested.ParentId)
              |> Option.defaultWith (fun () -> failwith "the nested test's parent was not discovered")

            Expect.equal parent.FullName "Tests+Nested" "the parent is the enclosing nested type"
            Expect.isFalse parent.IsLeaf "a grouping node is not runnable"
          }
        ]
      testList
        "Microsoft.Testing.Platform"
        [ testCaseAsync "it should discover the tests of a testing platform project"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true
                    DotNetRoot = Some(Path.Combine(workspaceRoot, "missing-dotnet")) }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server

            Workspace.build workspaceRoot

            let logs = System.Collections.Concurrent.ConcurrentBag<string>()

            use _ =
              event.Subscribe(fun (msgType: string, data: obj) ->
                if msgType = "test/testDiscoveryUpdate" then
                  let progress: TestDiscoveryUpdateNotification =
                    data :?> PlainNotification
                    |> _.Content
                    |> FsAutoComplete.JsonSerializer.readJson

                  progress.TestLogs |> Array.iter (fun log -> logs.Add log.Message))

            let! res = server.TestDiscoverTests()

            let actual =
              res
              |> TestDiscoveryResult.tryUnwrapTestDiscoveryResult
              |> List.filter _.IsLeaf
              |> List.map _.FullName

            Expect.contains
              actual
              "Tests.My test"
              (sprintf
                "the tests of a testing platform project are discovered; actual: %A; logs: %A"
                actual
                (List.ofSeq logs))

            let vsTestComplaints =
              logs |> Seq.filter (fun log -> log.Contains "Parameter 'sources'") |> List.ofSeq

            Expect.isEmpty vsTestComplaints "VSTest is not asked to discover from an empty source list"
          }

          testCaseAsync "it should run the tests of a testing platform project"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true
                    DotNetRoot = Some(Path.Combine(workspaceRoot, "missing-dotnet")) }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server

            Workspace.build workspaceRoot

            let runRequest: TestRunRequest =
              { LimitToProjects = None
                TestCaseFilter = None
                TestUids = None
                AttachDebugger = false }

            let! res = server.TestRunTests(runRequest)

            let actual =
              TestRunResult.tryUnwrapTestRunResult res
              |> List.map (fun tr -> tr.TestItem.FullName, tr.Outcome)

            Expect.contains
              actual
              ("Tests.My test", FsAutoComplete.TestServer.TestOutcome.Passed)
              "a testing platform project reports its outcomes"
          }

          testCaseAsync "a debug run requests attachment to the testing platform process"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server
            Workspace.build workspaceRoot

            use tokenSource = new CancellationTokenSource()
            let mutable processId = None
            use! _onCancel = Async.OnCancel(fun () -> tokenSource.Cancel())

            use _ =
              event.Subscribe(fun (msgType: string, data: obj) ->
                if msgType = "test/processWaitingForDebugger" then
                  processId <-
                    data :?> PlainNotification
                    |> _.Content
                    |> FsAutoComplete.JsonSerializer.readJson<int>
                    |> Some

                  tokenSource.Cancel())

            Expect.throwsT<System.OperationCanceledException>
              (fun () ->
                Async.RunSynchronously(
                  server.TestRunTests(
                    { LimitToProjects = None
                      TestCaseFilter = None
                      TestUids = None
                      AttachDebugger = true }
                  )
                  |> Async.Ignore,
                  cancellationToken = tokenSource.Token
                ))
              "the test run waits for the debugger response"

            Expect.isSome processId "the client was asked to attach to the testing platform application"
          }

          testCaseAsync "it should not run VSTest when a workspace has only testing platform projects"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server

            Workspace.build workspaceRoot

            let logs = System.Collections.Concurrent.ConcurrentBag<string>()

            use _ =
              event.Subscribe(fun (msgType: string, data: obj) ->
                if msgType = "test/testRunProgressUpdate" then
                  let progress: TestRunProgress =
                    data :?> PlainNotification
                    |> _.Content
                    |> FsAutoComplete.JsonSerializer.readJson

                  progress.TestLogs |> Array.iter (fun log -> logs.Add log.Message))

            let runRequest: TestRunRequest =
              { LimitToProjects = None
                TestCaseFilter = None
                TestUids = None
                AttachDebugger = false }

            let! _ = server.TestRunTests(runRequest)

            let vsTestComplaints =
              logs
              |> Seq.filter (fun log -> log.Contains "Value cannot be null")
              |> List.ofSeq

            Expect.isEmpty vsTestComplaints "VSTest is not asked to run a workspace that has no VSTest projects"
          }

          testCaseAsync "an empty uid selection must not run every testing platform test"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server
            Workspace.build workspaceRoot

            let runRequest: TestRunRequest =
              { LimitToProjects = None
                TestCaseFilter = None
                TestUids = Some [||]
                AttachDebugger = false }

            let! res = server.TestRunTests(runRequest)
            Expect.isEmpty (TestRunResult.tryUnwrapTestRunResult res) "no tests were selected"
          }

          testCaseAsync "a discovered uid runs only its selected testing platform test"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server
            Workspace.build workspaceRoot

            let! discovery = server.TestDiscoverTests()

            let selectedUid =
              discovery
              |> TestDiscoveryResult.tryUnwrapTestDiscoveryResult
              |> List.find (fun test -> test.IsLeaf && test.FullName = "Tests.My test")
              |> _.PlatformUid
              |> Option.get

            let runRequest: TestRunRequest =
              { LimitToProjects = None
                TestCaseFilter = None
                TestUids = Some [| selectedUid |]
                AttachDebugger = false }

            let! res = server.TestRunTests(runRequest)

            let actual =
              TestRunResult.tryUnwrapTestRunResult res
              |> List.map (fun result -> result.TestItem.FullName, result.Outcome)

            Expect.equal
              actual
              [ "Tests.My test", FsAutoComplete.TestServer.TestOutcome.Passed ]
              "only the selected test ran"
          }

          testCaseAsync "a VSTest-only filter must not run every testing platform test"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "MtpSampleProjects")

            let! server, event =
              serverInitialize
                workspaceRoot
                { defaultConfigDto with
                    EnableTestingPlatform = Some true }
                createServer

            do! waitForWorkspaceFinishedParsing event
            use server = server
            Workspace.build workspaceRoot

            let runRequest: TestRunRequest =
              { LimitToProjects = None
                TestCaseFilter = Some "FullyQualifiedName~My test"
                TestUids = None
                AttachDebugger = false }

            let! res = server.TestRunTests(runRequest)
            Expect.isError res "a VSTest expression cannot silently select all MTP tests"
          } ]
      testList
        "RunTests"
        [
          testCaseAsync "it should report tests of all basic outcomes"
          <| async {
            let workspaceRoot =
              Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects", "VSTest.XUnit.RunResults")

            let! server, _ = initializeServer workspaceRoot
            use server = server

            let buildResult = DotnetCli.build workspaceRoot
            Expect.equal buildResult.ExitCode 0 $"Build failed with:\n{buildResult.StdOut}\n{buildResult.StdErr}"

            let runRequest: TestRunRequest =
              {
                LimitToProjects = None
                TestCaseFilter = None
                TestUids = None
                AttachDebugger = false
              }

            let! res = server.TestRunTests(runRequest)

            TestRunResult.tryUnwrapTestRunResult res
            |> TestRunResult.expectOutcomes ExpectedTests.VSTestXUnitRunResults
          }

          testCaseAsync "it should report a processId when debugging a test project"
          <| async {
            let workspaceRoot =
              Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects", "VSTest.XUnit.RunResults")

            let! server, clientNotifications = initializeServer workspaceRoot

            use server = server

            let buildResult = DotnetCli.build workspaceRoot
            Expect.equal buildResult.ExitCode 0 $"Build failed with:\n{buildResult.StdOut}\n{buildResult.StdErr}"

            use tokenSource = new CancellationTokenSource()
            let mutable processIdSpy: int option = None
            use! _onCancel = Async.OnCancel(fun () -> tokenSource.Cancel())

            use _ =
              clientNotifications.Subscribe(fun (msgType: string, data: obj) ->
                if msgType = "test/processWaitingForDebugger" then
                  let processId: int =
                    data :?> PlainNotification
                    |> _.Content
                    |> FsAutoComplete.JsonSerializer.readJson

                  processIdSpy <- Some processId
                  tokenSource.Cancel())

            Expect.throwsT<System.OperationCanceledException>
              (fun () ->
                let runRequest: TestRunRequest =
                  {
                    LimitToProjects = None
                    TestCaseFilter = None
                    AttachDebugger = true
                  }

                Async.RunSynchronously(
                  server.TestRunTests(runRequest) |> Async.Ignore,
                  cancellationToken = tokenSource.Token
                ))
              ""

            Expect.isSome processIdSpy ""

            let maybeHangingTestProcess =
              System.Diagnostics.Process.GetProcesses()
              |> Array.tryFind (fun p -> Some p.Id = processIdSpy)

            Expect.isNone maybeHangingTestProcess "All test processes should be canceled with the test run"
          }

          testCaseAsync
            "it should inherit environment variables from it's parent, allowing tests to depend on environment variables"
          <| async {
            let workspaceRoot =
              Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects", "VSTest.XUnit.RunResults")

            let! server, _ = initializeServer workspaceRoot

            use server = server

            let buildResult = DotnetCli.build workspaceRoot
            Expect.equal buildResult.ExitCode 0 $"Build failed with:\n{buildResult.StdOut}\n{buildResult.StdErr}"

            System.Environment.SetEnvironmentVariable("dd586685-08f6-410c-a9f1-84530af117ab", "Set me")

            let! response =
              server.TestRunTests(
                {
                  LimitToProjects = None
                  TestCaseFilter = Some "FullyQualifiedName~Tests.Expects environment variable"
                  AttachDebugger = false
                }
              )

            let expected =
              [
                "Tests.Expects environment variable", FsAutoComplete.TestServer.TestOutcome.Passed
              ]

            TestRunResult.tryUnwrapTestRunResult response
            |> TestRunResult.expectOutcomes expected

            System.Environment.SetEnvironmentVariable("dd586685-08f6-410c-a9f1-84530af117ab", "")
          }

          testCaseAsync "it should ignore test project filters that aren't projects in the workspace"
          <| async {
            let workspaceRoot =
              Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects", "VSTest.XUnit.RunResults")

            let! server, _ = initializeServer workspaceRoot

            use server = server

            let buildResult = DotnetCli.build workspaceRoot
            Expect.equal buildResult.ExitCode 0 $"Build failed with:\n{buildResult.StdOut}\n{buildResult.StdErr}"

            let! response =
              server.TestRunTests(
                {
                  LimitToProjects =
                    Some
                      [
                        Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects", "Nope", "Nope.fsproj")
                      ]
                  TestCaseFilter = None
                  AttachDebugger = false
                }
              )

            let expected = []

            TestRunResult.tryUnwrapTestRunResult response
            |> TestRunResult.expectOutcomes expected
          }

          testCaseAsync "it should run only test projects in the project filter when specified"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects")

            let! server, _ = initializeServer workspaceRoot

            use server = server

            Workspace.build workspaceRoot

            let! response =
              server.TestRunTests(
                {
                  LimitToProjects =
                    Some
                      [
                        Path.Combine(
                          __SOURCE_DIRECTORY__,
                          "SampleTestProjects",
                          "VSTest.XUnit.RunResults",
                          "VSTest.XUnit.RunResults.fsproj"
                        )
                      ]
                  TestCaseFilter = None
                  AttachDebugger = false
                }
              )

            let expected = ExpectedTests.VSTestXUnitRunResults

            TestRunResult.tryUnwrapTestRunResult response
            |> TestRunResult.expectOutcomes expected
          }
          testCaseAsync "it should only attach the debugger for projects in the project filter if filter is specified"
          <| async {
            let workspaceRoot = Path.Combine(__SOURCE_DIRECTORY__, "SampleTestProjects")

            let! server, clientNotifications = initializeServer workspaceRoot

            use server = server

            Workspace.build workspaceRoot

            use tokenSource = new CancellationTokenSource()
            let mutable processIdSpy: int list = []
            use! _onCancel = Async.OnCancel(fun () -> tokenSource.Cancel())

            use _ =
              clientNotifications.Subscribe(fun (msgType: string, data: obj) ->
                if msgType = "test/processWaitingForDebugger" then
                  let processId: int =
                    data :?> PlainNotification
                    |> _.Content
                    |> FsAutoComplete.JsonSerializer.readJson

                  processIdSpy <- processId :: processIdSpy
                  tokenSource.Cancel())

            Expect.throwsT<System.OperationCanceledException>
              (fun () ->
                let runRequest: TestRunRequest =
                  {
                    LimitToProjects =
                      Some
                        [
                          Path.Combine(
                            __SOURCE_DIRECTORY__,
                            "SampleTestProjects",
                            "VSTest.XUnit.RunResults",
                            "VSTest.XUnit.RunResults.fsproj"
                          )
                        ]
                    TestCaseFilter = None
                    AttachDebugger = true
                  }

                Async.RunSynchronously(
                  server.TestRunTests(runRequest) |> Async.Ignore,
                  cancellationToken = tokenSource.Token
                ))
              ""

            Expect.hasLength processIdSpy 1 "Should only launch one process to debug"
          }
        ]
    ]
