-- | nlint's tests.
module Main (main) where

import Check (Check (..))
import Config
import Data.ByteString.Builder (toLazyByteString)
import Data.Text qualified as T
import Idea
import Lint
import Relude
import Source
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist)
import System.FilePath (replaceExtension, takeBaseName, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.Golden (findByExtension, goldenVsString)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (conjoin, elements, forAll, listOf, testProperty, (===))

-- | The golden tests for each tests/*.nix, and a few others.
main :: IO ()
main = do
  cases <- sort <$> findByExtension [".nix"] "tests"
  defaultMain
    $ testGroup
      "nlint"
      [ testGroup "golden" (map golden cases)
      , testCase "nixvim checks are off by default" $ do
          input <- decodeUtf8 <$> readFileBS "tests/nixvim.nix"
          linted <- lintOne (hintsOf (checksFor [])) False "tests/nixvim.nix" input
          assertBool "useRaw ran" (all ((/= "useRaw") . (.hint)) linted.ideas)
      , testCase "checks name every kind of node they find something in" . forM_ cases $ \path -> do
          input <- decodeUtf8 <$> readFileBS path
          let checks = checksFor [minBound ..]
              ideasOf cs = map showIdea . (.ideas) <$> lintOne (hintsOf cs) False path input
          named <- ideasOf checks
          everywhere <- ideasOf [check{nodes = [minBound ..]} | check <- checks]
          named @?= everywhere
      , testCase "JSON escapes" $ do
          let idea = Idea{hint = "h", severity = Hint, begin = Pos 1 2, end = Pos 3 4, from = "\"\\\b\f\n\r\t\x01\x1f/é😀\x7f", to = Nothing, why = "", edits = [], addsNames = False}
          decodeUtf8 (toLazyByteString (ideaJSON "a.nix" idea))
            @?= ( "{\"endColumn\":4,\"endLine\":3,\"file\":\"a.nix\",\"fixable\":false,"
                    <> "\"from\":\"\\\"\\\\\\b\\f\\n\\r\\t\\u0001\\u001f/é😀\x7f\","
                    <> "\"hint\":\"h\",\"severity\":\"Hint\",\"startColumn\":2,\"startLine\":1,\"to\":null,\"why\":\"\"}" ::
                    Text
                )
      , testGroup "config" configTests
      , testProperty "position counts lines and characters" . forAll (toText <$> listOf (elements "a \t\nä")) $ \t ->
          let src = mkSource t
              expected before = Pos (1 + T.count "\n" before) (1 + T.length (T.takeWhileEnd (/= '\n') before))
           in conjoin [position src (byteLength (T.take n t)) === expected (T.take n t) | n <- [0 .. T.length t]]
      ]

-- | What configs mean, what's wrong with them and which one is used.
configTests :: [TestTree]
configTests =
  [ testCase "without a config" $ do
      severities <- configured "" "a.nix"
      severities "etaReduce" @?= Just Hint
      severities "useRaw" @?= Nothing
      severities "nixError" @?= Just Error
  , testCase "later rules override earlier ones" $ do
      severities <- configured "- ignore: {}\n- warn: {name: [etaReduce, emptyLet]}\n- error: {name: emptyLet}" "a.nix"
      severities "etaReduce" @?= Just Warning
      severities "emptyLet" @?= Just Error
      severities "unusedArg" @?= Nothing
      severities "nixError" @?= Just Ignore
  , testCase "groups" $ do
      severities <- configured "- group: {name: nixvim}\n- group: {name: nixpkgs, enabled: true}\n- group: {name: nixpkgs, enabled: false}" "a.nix"
      severities "useRaw" @?= Just Hint
      severities "pname" @?= Nothing
  , testCase "naming a check turns it on without its group" $ do
      severities <- configured "- hint: {name: pname}\n- warn: {}" "a.nix"
      severities "pname" @?= Just Warning
      severities "sriHash" @?= Nothing
      severities "etaReduce" @?= Just Warning
  , testCase "within" $ do
      let yaml :: LByteString
          yaml = "- ignore: {name: etaReduce, within: [./tests/, '**/generated.nix', 'hosts/*/hw.nix']}"
          ignoredIn path = isNothing . ($ "etaReduce") <$> configured yaml path
      traverse ignoredIn ["tests/a/b.nix", "generated.nix", "a/generated.nix", "hosts/x/hw.nix"] >>= (@?= [True, True, True, True])
      traverse ignoredIn ["a.nix", "a/tests/b.nix", "tests.nix", "hosts/x/y/hw.nix", "/tests/a.nix"] >>= (@?= [False, False, False, False, False])
      everywhere <- configured "ignore: {name: etaReduce, within: .}" "a/b.nix"
      everywhere "etaReduce" @?= Nothing
  , testCase "arguments" $ (.arguments) <$> parseConfig "c" "- arguments: [--json]\n- arguments: --fix" @?= Right ["--json", "--fix"]
  , testCase "a config of only comments" $ parseConfig "c" "# - ignore: {}\n" @?= Right mempty
  , testCase "the default config can be read" $ do
      let commentedOut = T.unlines . mapMaybe (T.stripPrefix "# -" >=> Just . ("-" <>)) . lines
          yaml = defaultYaml (fromList [("etaReduce", 2)])
      parseConfig "c" (encodeUtf8 yaml) @?= Right mempty{rules = [Rule Ignore ["etaReduce"] Nothing Nothing]}
      assertBool "an example can't be read" (isRight (parseConfig "c" (encodeUtf8 (commentedOut yaml))))
  , testCase "mistakes" $ do
      let mistake yaml = leftToMaybe (parseConfig "c" yaml)
      mistake "- ignore: {}\n- warn: {name: etareduce}" @?= Just "c:2:16: There's no check called etareduce, did you mean etaReduce?"
      mistake "- group: {name: nixos}" @?= Just "c:1:17: There's no group called nixos, did you mean nixpkgs or nixvim?"
      mistake "- warm: {}" @?= Just "c:1:3: Expected ignore, hint, suggest, warn, error, functions, group or arguments, but got warm"
      mistake "- ignore: {nme: etaReduce}" @?= Just "c:1:12: Expected name or within, but got nme"
      mistake "- ignore: etaReduce" @?= Just "c:1:11: Expected fields, like {name: etaReduce}"
      assertBool "invalid YAML was read" (isJust (mistake "- ignore: {"))
  , testCase "mistakes in rules" $ do
      let mistake yaml = leftToMaybe (parseConfig "c" yaml)
          condition place = place <> "Expected a condition on the one-letter names of lhs, like isString x && x != y, with isAtom, isAttrs, isBool, isFunction, isList, isNumber, isPath, isString, isVar"
      mistake "- warn: {rhs: a}" @?= Just "c:1:10: Expected name or within, but got rhs"
      mistake "- warn: {lhs: null}" @?= Just "c:1:15: Expected code in quotes, like \"null\""
      mistake "- warn: {lhs: foo x, rhs: bar y}" @?= Just "c:1:27: y isn't in lhs, so it's unclear what to write for it"
      mistake "- warn: {lhs: foo _, rhs: bar _}" @?= Just "c:1:27: _ stands for code that's left out, so it can't be written"
      mistake "- warn: {lhs: x}" @?= Just "c:1:15: This would find any code"
      mistake "- warn: {lhs: foo x, rhs: bar (foo x)}" @?= Just "c:1:27: The rule would also find this"
      mistake "- warn: {lhs: '{ a = x; _ = _; }', rhs: x}" @?= Just "c:1:41: This would lose the bindings that _ = _; stands for"
      mistake "- warn: {lhs: let a = 1; in a}" @?= Just "c:1:15: One letter stands for any code, so a needs a longer name here"
      mistake "- warn: {lhs: f x, side: isstring x}"
        @?= Just (condition "c:1:26: ")
      mistake "- warn: {lhs: f x, side: isString y}" @?= Just (condition "c:1:26: ")
      mistake "- warn: {lhs: f x, name: etaReduce}" @?= Just "c:1:26: There's already a check called etaReduce"
      mistake "- functions: {within: a}" @?= Just "c:1:14: Expected the name of the function"
      assertBool "code that doesn't parse was read" (isJust (mistake "- warn: {lhs: 'f ('}"))
  , testCase "settings after a rule are about it too" $ do
      let severities path yaml = do
            config <- either (assertFailure . toString) pure (parseConfig "c" yaml)
            pure [(check.name, severity) | (check, severity) <- (lintsFor config [] path).checks, check.name `notElem` checkNames]
      severities "a.nix" "- ignore: {}\n- warn: {lhs: foo x, rhs: bar x}\n- hint: {lhs: baz}" >>= (@?= [("Use bar x", Warning), ("Avoid baz", Hint)])
      severities "a.nix" "- warn: {name: a, lhs: f x}\n- error: {name: a}\n- error: {name: b, lhs: f x}\n- ignore: {name: b}" >>= (@?= [("a", Error)])
      severities "a.nix" "- warn: {name: a, lhs: f x}\n- ignore: {}" >>= (@?= [])
      let within :: LByteString
          within = "- warn: {name: a, lhs: f x, within: hosts}\n- functions: {name: baz, within: hosts}"
      severities "a.nix" within >>= (@?= [("Avoid baz", Warning)])
      severities "hosts/a.nix" within >>= (@?= [("a", Warning)])
  , testCase "rules that undo each other leave the file" $ do
      config <- either (assertFailure . toString) pure (parseConfig "c" "- warn: {lhs: foo (bar x), rhs: bar (foo x)}\n- warn: {lhs: bar (foo x), rhs: foo (bar x)}")
      let text :: Text
          text = "foo (bar 1)"
      linted <- lintFiles True [(lintsFor config [] "a.nix", "a.nix", text)]
      map (fmap (\l -> (l.text, isJust l.problem))) linted @?= [Right (text, True)]
  , testCase "configs can name each other's rules" $ do
      let names = ruleNames <$> parseConfigs [("a", "- ignore: {name: useG}"), ("b", "- warn: {name: useG, lhs: f x}")]
      names @?= Right ["useG"]
  , testCase "ignored checks don't fix" $ do
      config <- either (assertFailure . toString) pure (parseConfig "c" "- ignore: {name: negatedBool}")
      linted <- lintFiles True [(lintsFor config [] "a.nix", "a.nix", "[ (!true) (let in 1) ]")]
      map (fmap (.text)) linted @?= [Right "[ (!true) 1 ]"]
  , testCase "the closest config is used, and else the global one" . withSystemTempDirectory "nlint" $ \temporary -> do
      dir <- canonicalizePath temporary
      let repo = dir </> "repo"
          elsewhere = dir </> "elsewhere"
          user = dir </> "user/nlint/config.yaml"
          system = dir </> "system/nlint/config.yaml"
          found here = findConfig here [user, system]
      traverse_ (createDirectoryIfMissing True) [repo </> "a/b", elsewhere, takeDirectory user, takeDirectory system]
      found (repo </> "a/b") >>= (@?= Nothing)
      writeFileText system ""
      found elsewhere >>= (@?= Just (elsewhere, system))
      writeFileText user ""
      found elsewhere >>= (@?= Just (elsewhere, user))
      writeFileText (repo </> ".nlint.yaml") ""
      found (repo </> "a/b") >>= (@?= Just (repo, repo </> ".nlint.yaml"))
      relativeTo repo (repo </> "a/../a/x.nix") >>= (@?= "a/x.nix")
  ]
  where
    -- How severe each check is for the file, if it runs.
    configured yaml path = do
      config <- either (assertFailure . toString) pure (parseConfig "c" yaml)
      let lints = lintsFor config [] path
      pure (\name -> if name == nixError then Just lints.nixErrors else listToMaybe [severity | (check, severity) <- lints.checks, check.name == name])

-- | tests/NAME.golden holds the ideas found in tests/NAME.nix and the file after fixing.
-- With a tests/NAME.yaml, that's the config.
-- Run @cabal test --test-options=--accept@ to write the golden files.
golden :: FilePath -> TestTree
golden path = goldenVsString (takeBaseName path) (replaceExtension path "golden") $ do
  input <- decodeUtf8 <$> readFileBS path
  -- Cases named after a group run with its checks, as with --nixvim or --nixpkgs.
  let groups = [g | (prefix, g) <- [("nixvim", Nixvim), ("nixpkgs", Nixpkgs)], prefix `isPrefixOf` takeBaseName path]
      yaml = replaceExtension path "yaml"
  hasConfig <- doesFileExist yaml
  config <- if hasConfig then either (assertFailure . toString) pure . parseConfig yaml =<< readFileLBS yaml else pure mempty
  let lints = if hasConfig then lintsFor config groups path else hintsOf (checksFor groups)
  linted <- lintOne lints False path input
  fixed <- lintOne lints True path input
  traverse_ (assertFailure . toString) fixed.problem
  when (any fixable fixed.ideas) $ assertFailure "fixing left fixable ideas"
  pure . encodeUtf8 $ T.unlines (map showIdea linted.ideas) <> "--- fixed\n" <> fixed.text

-- | Lints or fixes one file, which has to parse.
lintOne :: Lints -> Bool -> FilePath -> Text -> IO Linted
lintOne lints fixing path input =
  lintFiles fixing [(lints, path, input)] >>= \case
    [Right linted] -> pure linted
    results -> assertFailure (toString (T.unlines (lefts results)))

-- | An idea as a line of a golden file: where it is, the check,
-- the code before and after, and whether it can be fixed.
showIdea :: Idea -> Text
showIdea i =
  T.unwords [pos i.begin <> "-" <> pos i.end, i.hint, show i.from, "->", maybe "none" show i.to, if fixable i then "(fix)" else "(no fix)"]
  where
    pos p = show p.line <> ":" <> show p.column
