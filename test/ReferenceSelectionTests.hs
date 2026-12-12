-- | Real public CLI tests; run with reference-harness, not runtime-free Cabal.
module ReferenceSelectionTests (checkReferenceSelection, checkReferenceListing) where

import Control.Monad (unless)
import Control.Exception (IOException, evaluate, throwIO, try)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import ParallelTests (runWithWorkers)
import ReferencePolicy (discoverReferenceCases)
import ReferenceSelection
    ( referenceCases, caseKey, knownFailures, failureKey, failureReason
    , ReferenceMode(AllReferences), selectReferences )
import Paths_cost_translate (getDataFileName)
import System.Environment (getEnvironment, getExecutablePath)
import System.Directory
    ( Permissions(..), createDirectoryIfMissing, findExecutable, getPermissions, setPermissions
    , createDirectoryLink, copyFile, doesFileExist )
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeFileName)
import System.IO.Temp (withSystemTempDirectory)
import System.IO (hGetContents, hGetLine)
import System.Process
    ( CreateProcess(env, cwd, std_out, std_err, create_group), StdStream(CreatePipe)
    , callProcess, proc, readCreateProcessWithExitCode, readProcessWithExitCode
    , withCreateProcess, interruptProcessGroupOf, waitForProcess )
import System.Timeout (timeout)

checkReferenceSelection :: IO ()
checkReferenceSelection = do
    environment <- getEnvironment
    unless (lookup "REFERENCE_NEGATIVE_CRASH_CHILD" environment == Just "1") checkSelection

checkSelection :: IO ()
checkSelection = do
    checkParallelWorkers
    executable <- getExecutablePath
    checkHLintOverride executable
    checkRunnerCrashes executable
    checkInjectedContinuation executable
    checkNegativeComparerCrash executable
    let recovered arguments = withComparisonOutcome True executable "" ($ arguments)
    (referenceStatus, referenceOut, referenceErr) <- recovered
        ["anf-scoped-renaming", "identity", "anf-scoped-renaming"]
    let shadowedKey = "anf-scoped-renaming:test/cases/anf-scoped-renaming/Shadowed.hs"
        renamedKey = "anf-scoped-renaming:test/cases/anf-scoped-renaming/Renamed.hs"
        identityKey = "identity:test/cases/identity/Example.hs"
        deferredKeys = map failureKey knownFailures
        recoveredCount = length (filter (`elem` deferredKeys) [renamedKey, shadowedKey])
        referenceKeys =
            [renamedKey
            ,shadowedKey
            ,identityKey]
        reports = filter (\line -> any (`isInfixOf` line) referenceKeys &&
            any (`isPrefixOf` line) ["PASS: ", "FAIL: "]) (lines referenceOut)
    unless (referenceStatus == ExitSuccess &&
            reports == ["PASS: " ++ renamedKey, "PASS: " ++ shadowedKey, "PASS: " ++ identityKey] &&
            "Reference summary: 3 passed, 0 failed" `isInfixOf` referenceOut &&
            ("recovered: " ++ show recoveredCount ++ " (manual promotion required)") `isInfixOf` referenceOut) $
        fail ("reference selection must isolate every source and accept recoveries without promotion\n" ++
            childResult referenceStatus referenceOut referenceErr)
    (listedStatus, listedOut, listedErr) <- readProcessWithExitCode executable
        ["--list-reference-cases", "identity", "anf-scoped-renaming"] ""
    unless (listedStatus == ExitSuccess &&
            all (`isInfixOf` listedOut) referenceKeys &&
            "success\tidentity:test/cases/identity/Example.hs" `isInfixOf` listedOut &&
            "sh scripts/stack-test.sh cost-translate --test-arguments='identity:test/cases/identity/Example.hs'" `isInfixOf` listedOut &&
            not ("Reference fixtures and logs:" `isInfixOf` listedOut)) $
        fail ("reference listing must expose every source and a strict rerun command without execution\n" ++
            childResult listedStatus listedOut listedErr)
    checkAccepted executable ["--success", "identity", "identity"]
        ["PASS: identity:test/cases/identity/Example.hs"]
    checkAccepted executable ["--known-failures", "identity"] []
    (knownStatus, knownOut, knownErr) <- recovered
        ["--known-failures", renamedKey]
    unless (knownStatus == ExitSuccess &&
            (if renamedKey `elem` deferredKeys then
                filter ("PASS: " `isPrefixOf`) (lines knownOut) == ["PASS: " ++ renamedKey] &&
                "Reference summary: 1 passed, 0 failed" `isInfixOf` knownOut &&
                "known failures remaining: 0, recovered: 1" `isInfixOf` knownOut &&
                "Recovered known failure:" `isInfixOf` knownOut
             else not ("Reference fixtures and logs:" `isInfixOf` knownOut))) $
        fail ("known failures must accept recoveries without automatically changing classification\n" ++
            childResult knownStatus knownOut knownErr)
    (sourceStatus, sourceOut, sourceErr) <- recovered
        ["--all-references", renamedKey, identityKey, renamedKey]
    unless (sourceStatus == ExitSuccess &&
            filter (\line -> any (`isPrefixOf` line) ["PASS: ", "FAIL: "]) (lines sourceOut) ==
                ["PASS: " ++ renamedKey, "PASS: " ++ identityKey] &&
            "Reference summary: 2 passed, 0 failed" `isInfixOf` sourceOut) $
        fail ("source-key selectors must isolate one variant and retain registry order\n" ++
            childResult sourceStatus sourceOut sourceErr)
    withSystemTempDirectory "reference-selection-setup-" $ \emptyPath -> do
        environment <- getEnvironment
        let child = (proc executable ["--all-references", "anf-scoped-renaming", "identity"])
                {env = Just (("PATH", emptyPath) : filter ((/= "PATH") . fst) environment)}
        (status, out, err) <- readCreateProcessWithExitCode child ""
        unless (status /= ExitSuccess && "setup error:" `isInfixOf` err &&
                not (any (`isInfixOf` out) ["FAIL: ", "PASS: ", "Reference summary:"])) $
            fail ("setup errors must be fatal, not reported as reference regressions\n" ++ childResult status out err)
    checkInterrupted executable
    checkCompilerCrashes executable
    checkMissingRuntimeCompilerCrash executable
    putStrLn "PASS: reference-selection / per-source isolation, strict failures, continuation, listing and mode selection"

checkParallelWorkers :: IO ()
checkParallelWorkers =
    withSystemTempDirectory "reference-workers-" $ \root -> do
        let shell command = ["-ec", "cd \"$1\"; " ++ command, "worker", root]
            run commands action = fst <$> runWithWorkers "/bin/sh" (map shell commands) action
            local = callProcess "/bin/sh" . shell
            awaitBoth = ": <first; : <second"
            -- Each blocked sibling holds a writer open before signalling readiness.
            -- The reader sees EOF only when both have been cancelled.
            blocked ready = "exec 3>live; : >" ++ ready ++ "; : <never"
            cancellation commands action = timeout 10000000 $
                withCreateProcess (proc "cat" [root </> "live"]) $ \_ _ _ reader -> do
                    outcome <- try (run commands action)
                    status <- waitForProcess reader
                    pure (outcome, status)
        callProcess "mkfifo" (map (root </>) ["first", "second", "join", "live", "never"])

        -- Neither worker can finish until both have met the local action.
        together <- timeout 10000000 $ run [": >first; : >join", ": >second; : <join"]
            (local awaitBoth >> pure True)
        unless (together == Just True) $
            fail "both workers and the local action must make concurrent progress"

        mismatch <- timeout 10000000 $ run [": >first; : >a", ": <first; : >b"] (pure False)
        finished <- mapM (doesFileExist . (root </>)) ["a", "b"]
        unless (mismatch == Just False && and finished) $
            fail "an ordinary reference mismatch must let both workers finish"

        workerFailure <- cancellation [blocked "first", awaitBoth ++ "; : >failed; exit 7"]
            (local (blocked "second") >> pure True)
        reachedFailure <- doesFileExist (root </> "failed")
        case workerFailure of
            Just (Left (_ :: IOException), ExitSuccess) | reachedFailure -> pure ()
            _ -> fail ("worker failure must cancel both siblings and propagate: " ++ show workerFailure)

        localFailure <- cancellation [blocked "first", blocked "second"]
            (local awaitBoth >> throwIO (ExitFailure 23))
        unless (localFailure == Just (Left (ExitFailure 23), ExitSuccess)) $
            fail ("local exception must cancel both workers and propagate: " ++ show localFailure)

checkHLintOverride :: FilePath -> IO ()
checkHLintOverride executable =
    withSystemTempDirectory "reference-hlint-" $ \root -> do
        environment <- getEnvironment
        let wrapper = root </> "selected linter"
            child = (proc executable ["manual-thunk-arguments", "generated-warnings-minimal"])
                {env = Just (("HLINT", wrapper) : filter ((/= "HLINT") . fst) environment)}
        writeFile wrapper "#!/bin/sh\necho \"selected HLint: ${1##*/}\" >&2\nexit 1\n"
        permissions <- getPermissions wrapper
        setPermissions wrapper permissions {executable = True}
        (status, out, err) <- readCreateProcessWithExitCode child ""
        unless (status == ExitFailure 1 && all (`isInfixOf` err)
                ["selected HLint: ThunkArguments.hs", "selected HLint: Generated.hs"]) $
            fail ("manual and generated checks must use the selected HLint\n" ++ childResult status out err)

checkInjectedContinuation :: FilePath -> IO ()
checkInjectedContinuation executable = do
    withComparisonFailure executable "test/cases/top-level-function-interface/Control.hs" $ \run -> do
        (status, out, err) <- run
            ["top-level-function-interface", "identity", "top-level-function-interface"]
        unless (status /= ExitSuccess &&
                filter (\line -> any (`isPrefixOf` line) ["PASS: ", "FAIL: "]) (lines out) ==
                    ["PASS: identity:test/cases/identity/Example.hs"
                    ,"FAIL: top-level-function-interface:test/cases/top-level-function-interface/Control.hs"
                    ,"PASS: top-level-function-interface:test/cases/top-level-function-interface/WithValue.hs"] &&
                "Reference summary: 2 passed, 1 failed" `isInfixOf` out &&
                "Artifacts:" `isInfixOf` err &&
                "injected comparison failure: setup error: ordinary payload" `isInfixOf` err) $
            fail ("ordinary comparison payloads must not change fatal setup classification\n" ++
                childResult status out err)
    case knownFailures of
        [] -> pure ()
        record:_ -> withComparisonFailure executable "" $ \run -> do
            let key = failureKey record
            (status, out, err) <- run ["--known-failures", key]
            unless (status /= ExitSuccess &&
                    filter ("FAIL: " `isPrefixOf`) (lines out) == ["FAIL: " ++ key] &&
                    "Reference summary: 0 passed, 1 failed" `isInfixOf` out &&
                    "known failures remaining: 1" `isInfixOf` out &&
                    ("Known failure remains: " ++ failureReason record) `elem` lines err &&
                    "generated-code type error" `isInfixOf` err) $
                fail ("injected known failures must retain strict nonzero status\n" ++ childResult status out err)

withComparisonFailure :: FilePath -> FilePath ->
    (([String] -> IO (ExitCode, String, String)) -> IO a) -> IO a
withComparisonFailure = withComparisonOutcome False

withComparisonOutcome :: Bool -> FilePath -> FilePath ->
    (([String] -> IO (ExitCode, String, String)) -> IO a) -> IO a
withComparisonOutcome recovered executable source action =
    withSystemTempDirectory "reference-selection-comparison-" $ \root -> do
        realGhc <- findExecutable "ghc" >>= maybe (fail "comparison injection needs ghc") pure
        fixture <- getDataFileName source
        environment <- getEnvironment
        let commands = root </> "commands"
            wrapper = commands </> "ghc"
            injected =
                [("PATH", commands ++ ":" ++ fromMaybe "" (lookup "PATH" environment))
                ,("REFERENCE_REAL_GHC", realGhc), ("REFERENCE_FAILURE_SOURCE", if null source then "" else fixture)
                ,("REFERENCE_RECOVERY", if recovered then "1" else "0")]
            run arguments = readCreateProcessWithExitCode
                (proc executable arguments)
                    {env = Just (injected ++ filter (\(key, _) -> key `notElem` map fst injected) environment)} ""
        createDirectoryIfMissing True commands
        writeFile wrapper (compilerWrapper "\"$REFERENCE_REAL_GHC\" \"$@\""
            ["if [ \"$REFERENCE_RECOVERY\" = 0 ] && [ -z \"$REFERENCE_FAILURE_SOURCE\" ]; then"
            ,"  case \"$*\" in *-fno-code*Generated.hs*)"
            ,"    echo 'Example.hs:1:1: error: user payload \"ghc: panic!\" and \"ghc-9.10.3: panic!\"' >&2; exit 1 ;; esac"
            ,"fi"]
            ["if [ \"$REFERENCE_RECOVERY\" = 1 ]; then exec \"$0.real\" \"$2\" \"$2\"; fi"
            ,"sandbox=${1%/*}"
            ,"if /usr/bin/cmp -s \"$REFERENCE_FAILURE_SOURCE\" \"$sandbox/Example.hs\"; then"
            ,"  echo 'injected comparison failure: setup error: ordinary payload' >&2"
            ,"  exit 1", "fi", "exec \"$0.real\" \"$@\""])
        permissions <- getPermissions wrapper
        setPermissions wrapper permissions {executable = True}
        action run

compilerWrapper :: String -> [String] -> [String] -> String
compilerWrapper compileCommand beforeCompilation comparerBody = unlines $
    ["#!/bin/sh", "set -eu"] ++ beforeCompilation ++
    [compileCommand
    ,"output=", "previous=", "for argument do"
    ,"  if [ \"$previous\" = -o ]; then output=$argument; fi"
    ,"  previous=$argument", "done"
    ,"case \"$output\" in */compare)"
    ,"  /bin/mv \"$output\" \"$output.real\""
    ,"  /bin/cat > \"$output\" <<'COMPARER'"
    ,"#!/bin/sh"] ++ comparerBody ++
    ["COMPARER", "  /bin/chmod +x \"$output\"", ";;", "esac"]

checkNegativeComparerCrash :: FilePath -> IO ()
checkNegativeComparerCrash executable =
    withSystemTempDirectory "reference-negative-crash-" $ \root -> do
        realGhc <- findExecutable "ghc" >>= maybe (fail "negative crash test needs ghc") pure
        environment <- getEnvironment
        let wrapper = root </> "ghc"
            injected =
                [("PATH", root ++ ":" ++ fromMaybe "" (lookup "PATH" environment))
                ,("REFERENCE_REAL_GHC", realGhc)]
        writeFile wrapper (compilerWrapper
            ("'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) realGhc ++ "' \"$@\"") []
            ["case \"$1\" in *WrongValue.hs-*) kill -TERM \"$$\" ;; esac"
            ,"exec \"$0.real\" \"$@\""])
        permissions <- getPermissions wrapper
        setPermissions wrapper permissions {executable = True}
        (status, out, err) <- readCreateProcessWithExitCode
            (proc executable ["reference-harness"])
                {env = Just (("REFERENCE_NEGATIVE_CRASH_CHILD", "1") :
                    injected ++ filter (\(key, _) -> key `notElem` map fst injected) environment)} ""
        unless (status /= ExitSuccess && "process crashed" `isInfixOf` err &&
                not ("PASS: reference-harness" `isInfixOf` out)) $
            fail ("negative specimens must not accept a crashed comparer as a rejection\n" ++
                childResult status out err)
        putStrLn "PASS: reference-harness / negative-specimen comparer crashes are fatal"

data CompilerStage = CandidateCompiler | ObserverCompiler | AllocatorCompiler
    | ManualWarningCompiler | GeneratedWarningCompiler | DuplicateCompiler

checkRunnerCrashes :: FilePath -> IO ()
checkRunnerCrashes executable =
    mapM_ (\runner -> mapM_ (check runner) crashes)
        [("name-hygiene", "hygiene-*Observe.hs", "Hygiene fixtures and logs: ")
        ,("builtin-support", "builtins-minimal-*Observe.hs", "Builtin fixtures and logs: ")
        ,("failures", "failure-checks-*InputVariable.hs", "Failure fixtures and logs: ")
        ,("local-values", "cost-local-values-*/pure", "Local-value fixtures and logs: ")
        ,("grammar-properties", "cost-grammar-properties-*", "Grammar properties and logs: ")]
  where
    crashes =
        [("signal after stdout", "kill -TERM \"$$\"", "process crashed")
        ,("raw panic after stdout",
          "echo \"ghc: panic! (the 'impossible' happened)\" >&2; exit 1", "process crashed")
        ,("versioned panic after stdout",
          "echo \"ghc-9.10.3: panic! (the 'impossible' happened)\" >&2; exit 1", "process crashed")
        ,("missing package after stdout",
          "echo 'cannot satisfy -package injected' >&2; exit 1", "cannot satisfy -package")]
    check (selector, target, prefix) (label, crash, diagnostic) =
        withSystemTempDirectory ("reference-" ++ selector ++ "-crash-") $ \root -> do
            realGhc <- findExecutable "ghc" >>= maybe (fail "runner crash test needs ghc") pure
            environment <- getEnvironment
            let wrapper = root </> "ghc"
                injected =
                    [("PATH", root ++ ":" ++ fromMaybe "" (lookup "PATH" environment))
                    ,("REFERENCE_REAL_GHC", realGhc)]
            writeFile wrapper (compilerWrapper "\"$REFERENCE_REAL_GHC\" \"$@\""
                ["case \"$*\" in *" ++ target ++ "*)"
                ,"  printf compiler-progress; " ++ crash ++ " ;; esac"]
                ["exec \"$0.real\" \"$@\""])
            permissions <- getPermissions wrapper
            setPermissions wrapper permissions {executable = True}
            (status, out, err) <- readCreateProcessWithExitCode
                (proc executable (selector : ["grammar-properties" | selector /= "grammar-properties"]))
                    {env = Just (injected ++ filter (\(key, _) -> key `notElem` map fst injected) environment)} ""
            let artifacts = [path | line <- lines out,
                    Just path <- [stripPrefix prefix line]]
                fatal = takeFileName executable ++ ": reference setup error: "
            case artifacts of
                first:_ -> writeFile (first </> "fatal-control.log") (childResult status out err)
                [] -> pure ()
            unless (status == ExitFailure 1 &&
                    length artifacts == 1 &&
                    length (filter (fatal `isPrefixOf`) (lines err)) == 1 &&
                    diagnostic `isInfixOf` err && "compiler-progress" `isInfixOf` err &&
                    length (filter ("CHECK " `isPrefixOf`) (lines out)) <= 1 &&
                    not ("REPLAY seed=17 " `isInfixOf` out) &&
                    not (selector /= "grammar-properties" && "Grammar properties and logs:" `isInfixOf` out) &&
                    not (any (\line -> any (`isPrefixOf` line)
                        ["PASS: ", "FAIL: ", "RUNTIME "]) (lines out))) $
                fail (selector ++ " compiler " ++ label ++ " must stop before later groups or cases\n" ++
                    childResult status out err)
            putStrLn ("PASS: reference-selection / " ++ selector ++ " compiler " ++ label ++
                " is fatal; artifacts: " ++ unwords artifacts)

checkCompilerCrashes :: FilePath -> IO ()
checkCompilerCrashes executable = do
    inventory <- referenceCases <$> discoverReferenceCases
    mapM_ (check inventory DuplicateCompiler)
        [("signal resembling rejection", "echo 'Duplicate instance declarations' >&2; kill -TERM \"$$\"")
        ,("raw panic resembling rejection",
          "echo \"ghc: panic! (the 'impossible' happened)\" >&2; " ++
          "echo 'Duplicate instance declarations' >&2; exit 1")
        ,("versioned panic resembling rejection",
          "echo \"ghc-9.10.3: panic! (the 'impossible' happened)\" >&2; " ++
          "echo 'Duplicate instance declarations' >&2; exit 1")]
    mapM_ (\stage -> mapM_ (check inventory stage)
        [versionedPanicAfterStdout
        ,("signal after stdout", "printf compiler-progress; kill -TERM \"$$\"")
        ,("raw panic after stdout",
          "printf compiler-progress; echo \"ghc: panic! (the 'impossible' happened)\" >&2; exit 1")])
        [ManualWarningCompiler, GeneratedWarningCompiler]
    check inventory AllocatorCompiler
        ("versioned panic resembling rejection",
         "echo \"ghc-9.10.3: panic! (the 'impossible' happened)\" >&2; " ++
         "echo 'No instance for MonadState' >&2; exit 1")
    mapM_ (check inventory ObserverCompiler) [versionedPanicAfterStdout, versionedPanic]
    mapM_ (check inventory CandidateCompiler)
        [("signal", "kill -TERM \"$$\"")
        ,("exit-1 panic", "echo \"ghc: panic! (the 'impossible' happened)\" >&2; exit 1")
        ,versionedPanic
        ,versionedPanicAfterStdout]
  where
    panicCommand = "echo \"ghc-9.10.3: panic! (the 'impossible' happened)\" >&2; exit 1"
    versionedPanic =
        ("versioned exit-1 panic", panicCommand)
    versionedPanicAfterStdout =
        ("versioned exit-1 panic after stdout", "printf compiler-progress; " ++ panicCommand)
    check inventory stage (label, crash) =
        withSystemTempDirectory "reference-selection-crash-" $ \root -> do
            realGhc <- findExecutable "ghc" >>= maybe (fail "compiler crash test needs ghc") pure
            environment <- getEnvironment
            let (target, context, arguments, diagnostic, artifactMessage) = case stage of
                    CandidateCompiler ->
                        ("Generated.hs", "candidate", ["--all-references", "anf-scoped-renaming", "identity"],
                         "setup error: generated module compiler crashed", "Reference fixtures and logs:")
                    ObserverCompiler ->
                        ("Observe.hs", "observer", ["--all-references", "anf-scoped-renaming", "identity"],
                         "reference setup error:", "Reference fixtures and logs:")
                    AllocatorCompiler ->
                        ("/Get.hs", "allocator rejection", ["runtime-allocator"],
                         "reference setup error:", "Allocator contract clients and logs:")
                    ManualWarningCompiler ->
                        ("source-objects", "manual warning", ["manual-terminal-do"],
                         "reference setup error:", "Reference fixtures and logs:")
                    GeneratedWarningCompiler ->
                        ("-Wall*-Werror*-package", "generated warning", ["generated-warnings-minimal"],
                         "reference setup error:", "Reference fixtures and logs:")
                    DuplicateCompiler ->
                        ("/DuplicateGeneric.hs", "duplicate instance rejection", ["generated-construction"],
                         "reference setup error:", "Reference fixtures and logs:")
                wrapper = root </> "ghc"
                injected =
                    [("PATH", root ++ ":" ++ fromMaybe "" (lookup "PATH" environment))
                    ,("REFERENCE_REAL_GHC", realGhc)]
                selected = selectReferences AllReferences arguments inventory
            -- Even a single-case warning control must prove that a later
            -- registered case is not entered after the fatal compiler fault.
            childArguments <- case selected of
                [first] -> case drop 1 (dropWhile ((/= caseKey first) . caseKey) inventory) of
                    next:_ -> pure ["--all-references", caseKey first, caseKey next]
                    [] -> fail "compiler crash control needs a following reference case"
                _ -> pure arguments
            writeFile wrapper (compilerWrapper "\"$REFERENCE_REAL_GHC\" \"$@\""
                ["case \"$*\" in *" ++ target ++ "*)", "  " ++ crash ++ " ;; esac"]
                ["exec \"$0.real\" \"$@\""])
            permissions <- getPermissions wrapper
            setPermissions wrapper permissions {executable = True}
            (status, out, err) <- readCreateProcessWithExitCode
                (proc executable childArguments)
                    {env = Just (injected ++ filter (\(key, _) -> key `notElem` map fst injected) environment)} ""
            let fatal = takeFileName executable ++ ": reference setup error: "
                output = lines out
                starts = [key | line <- output, Just key <- [stripPrefix "Reference case: " line]]
                -- Optimizer and infrastructure PASS lines are not terminal
                -- case reports. Only an exact full inventory key completes one.
                completed = [(verdict, caseKey item) | line <- output, item <- inventory,
                    verdict <- ["PASS", "FAIL"], line == verdict ++ ": " ++ caseKey item]
                continuation = ["FAIL: ", "Reference summary:", "Reference policy summary:",
                    "Recovered known failure:"]
            unless (status == ExitFailure 1 &&
                    length (filter (fatal `isPrefixOf`) (lines err)) == 1 &&
                    diagnostic `isInfixOf` err &&
                    starts == map caseKey (take 1 selected) && null completed &&
                    not (any (\line -> any (`isPrefixOf` line) continuation) output) &&
                    not (any (`isInfixOf` err) ["Success case regression", "Known failure remains:", "Failure log:"]) &&
                    (case stage of
                        DuplicateCompiler -> not ("PASS: generated-construction / nominal observer support" `isInfixOf` out)
                        _ -> (case stage of
                                AllocatorCompiler -> not ("PASS: runtime-allocator /" `isInfixOf` out)
                                _ -> True) &&
                            length (filter (artifactMessage `isPrefixOf`) (lines out)) == 1)) $
                fail (context ++ " compiler " ++ label ++ " must stop the suite before later cases\n" ++
                    childResult status out err)
            putStrLn ("PASS: reference-selection / " ++ context ++ " compiler " ++ label ++ " is fatal")

checkMissingRuntimeCompilerCrash :: FilePath -> IO ()
checkMissingRuntimeCompilerCrash executable =
    mapM_ check
        [("signal", "kill -TERM \"$$\"")
        ,("panic", "echo \"ghc: panic! (the 'impossible' happened)\" >&2; exit 1")
        ,("versioned panic", "echo \"ghc-9.10.3: panic! (the 'impossible' happened)\" >&2; exit 1")]
  where
    check (label, crash) =
        withSystemTempDirectory "reference-missing-runtime-crash-" $ \root -> do
            realGhc <- findExecutable "ghc" >>= maybe (fail "diagnostic crash test needs ghc") pure
            environment <- getEnvironment
            let wrapper = root </> "ghc"
                injected =
                    [("PATH", root ++ ":" ++ fromMaybe "" (lookup "PATH" environment))
                    ,("REFERENCE_REAL_GHC", realGhc)]
            writeFile wrapper (compilerWrapper "\"$REFERENCE_REAL_GHC\" \"$@\""
                ["case \"$*\" in *cost-translate-missing-runtime-*Generated.hs*)"
                ,"  " ++ crash ++ " ;; esac"]
                ["exec \"$0.real\" \"$@\""])
            permissions <- getPermissions wrapper
            setPermissions wrapper permissions {executable = True}
            (status, out, err) <- readCreateProcessWithExitCode
                (proc executable ["diagnostics"])
                    {env = Just (injected ++ filter (\(key, _) -> key `notElem` map fst injected) environment)} ""
            unless (status /= ExitSuccess &&
                    "PASS: CLI syntax" `isInfixOf` out &&
                    not ("PASS: CLI missing runtime is a setup error" `isInfixOf` out) &&
                    "missing runtime diagnostic:" `isInfixOf` err &&
                    "generated module compiler crashed" `isInfixOf` err) $
                fail ("missing-runtime diagnostics must reject a compiler " ++ label ++ "\n" ++
                    childResult status out err)
            putStrLn ("PASS: reference-selection / missing-runtime compiler " ++ label ++ " is fatal")

checkInterrupted :: FilePath -> IO ()
checkInterrupted executable =
    withCreateProcess (proc executable ["--all-references", "identity"])
        {std_out = CreatePipe, std_err = CreatePipe, create_group = True} $ \_ output errors child ->
        case (output, errors) of
            (Just outHandle, Just errHandle) -> do
                result <- timeout 60000000 $ do
                    let awaitArtifacts = do
                            line <- hGetLine outHandle
                            unless ("Reference fixtures and logs:" `isPrefixOf` line) awaitArtifacts
                    awaitArtifacts
                    interruptProcessGroupOf child
                    status <- waitForProcess child
                    out <- hGetContents outHandle
                    err <- hGetContents errHandle
                    _ <- evaluate (length out + length err)
                    pure (status, out, err)
                case result of
                    Just (status, out, err) | status /= ExitSuccess &&
                        not (any (`isInfixOf` out) ["FAIL: ", "Reference summary:"]) &&
                        not ("FAIL: " `isInfixOf` err) -> pure ()
                    _ -> fail ("UserInterrupt must propagate without becoming a reference failure: " ++ show result)
            _ -> fail "reference interrupt test requires child output pipes"

checkReferenceListing :: IO ()
checkReferenceListing = do
    executable <- getExecutablePath
    inventory <- map caseKey . referenceCases <$> discoverReferenceCases
    allRows <- listing executable ["--all-references", "--list-reference-cases"]
    successRows <- listing executable ["--success", "--list-reference-cases"]
    knownRows <- listing executable ["--known-failures", "--list-reference-cases"]
    let catalogKeys = map failureKey knownFailures
        knownPrefix record = "known-failure\t" ++ failureKey record ++ "\t" ++ failureReason record ++ "\t"
        key row = takeWhile (/= '\t') (drop 1 (dropWhile (/= '\t') row))
        allKeys = map key allRows
        successKeys = map key successRows
        knownKeys = map key knownRows
    unless (allKeys == inventory &&
            successKeys == filter (`notElem` catalogKeys) inventory &&
            knownKeys == filter (`elem` catalogKeys) inventory &&
            all ("success\t" `isPrefixOf`) successRows &&
            all (\record -> any (knownPrefix record `isPrefixOf`) knownRows) knownFailures &&
            all ("sh scripts/stack-test.sh cost-translate --test-arguments=" `isInfixOf`) allRows) $
        fail "reference listings must partition the complete discovered source inventory in registry order"
    checkInstalledListing executable allRows
  where
    listing executable arguments = do
        (status, out, err) <- readProcessWithExitCode executable arguments ""
        unless (status == ExitSuccess && not ("Reference fixtures and logs:" `isInfixOf` out)) $
            fail ("listing must not execute references\n" ++ childResult status out err)
        pure (lines out)

checkInstalledListing :: FilePath -> [String] -> IO ()
checkInstalledListing executable expectedRows =
    withSystemTempDirectory "reference-installed-listing-" $ \root -> do
        environment <- getEnvironment
        let datadir = root </> "data"
        createDirectoryIfMissing True datadir
        mapM_ (\directory -> getDataFileName directory >>= \source ->
            createDirectoryLink source (datadir </> directory)) ["test", "examples", "integration"]
        getDataFileName "cost-translate.cabal" >>= \source ->
            copyFile source (datadir </> "cost-translate.cabal")
        -- Only the data directory contains the manifest; the child's working
        -- directory must not trigger Main's preference for checkout fixtures.
        (status, out, err) <- readCreateProcessWithExitCode
            (proc executable ["--list-reference-cases"])
                {cwd = Just root, env = Just (("cost_translate_datadir", datadir) :
                    filter ((/= "cost_translate_datadir") . fst) environment)} ""
        unless (status == ExitSuccess && lines out == expectedRows) $
            fail ("installed fixture data must yield the complete reference listing outside the checkout\n" ++
                childResult status out err)

checkAccepted :: FilePath -> [String] -> [String] -> IO ()
checkAccepted executable selectors expectedPasses = do
    (status, out, err) <- readProcessWithExitCode executable selectors ""
    unless (status == ExitSuccess && filter ("PASS: " `isPrefixOf`) (lines out) == expectedPasses) $
        fail ("reference selection ran unexpected cases: " ++ show selectors ++ "\n" ++
            childResult status out err)

childResult :: ExitCode -> String -> String -> String
childResult status out err = unlines
    ["exit status: " ++ show status, "stdout: " ++ show out, "stderr: " ++ show err]
