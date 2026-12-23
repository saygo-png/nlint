-- | The @.nlint.yaml@ that says which checks run where, which works like hlint's @.hlint.yaml@:
-- a list of settings, where later ones override earlier ones.
module Config (
  Config (..),
  Rule (..),
  lintsFor,

  -- * Files
  parseConfig,
  loadConfig,
  globalConfigs,
  findConfig,
  relativeTo,
  knownCheck,
  defaultYaml,
) where

import Check (Check (..))
import Control.Exception (IOException, try)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.YAML (Node (..), Pos (..), Scalar (..))
import Data.YAML qualified as Y
import Idea (Severity (..))
import Lint
import Relude hiding (group)
import System.Directory (XdgDirectory (..), XdgDirectoryList (..), canonicalizePath, doesFileExist, getCurrentDirectory, getXdgDirectory, getXdgDirectoryList)
import System.FilePath (dropTrailingPathSeparator, makeRelative, normalise, takeDirectory, takeFileName, (</>))
import System.FilePattern (FilePattern, (?==))

-- | What config files say. The later of two overrides the earlier.
data Config = Config
  { arguments :: [Text]
  -- ^ Command line arguments, which go before the ones nlint is run with.
  , groups :: [(Group, Bool)]
  -- ^ Whether the checks of a group are on.
  , rules :: [Rule]
  }
  deriving stock (Show, Eq)

instance Semigroup Config where
  a <> b = Config (a.arguments <> b.arguments) (a.groups <> b.groups) (a.rules <> b.rules)

instance Monoid Config where
  mempty = Config [] [] []

-- | How severe ideas are, like @warn: {name: etaReduce, within: tests}@.
data Rule = Rule
  { severity :: Severity
  , names :: [Text]
  -- ^ The checks it's about, or none for every check that's on.
  , within :: Maybe [FilePattern]
  -- ^ The files and directories it's about, if not all of them.
  }
  deriving stock (Show, Eq)

-- | What to look for in the file, given as 'relativeTo' the config: the default checks and those of the groups,
-- of the config or on for other reasons, as the rules say. A rule that names a check turns it on
-- without its group, but one for every check doesn't, as groups would be wrong for some files.
lintsFor :: Config -> [Group] -> FilePath -> Lints
lintsFor config alsoOn path =
  Lints
    { checks =
        [ (check, severity)
        | (group, checks) <- allChecks
        , check <- checks
        , Just severity <- [classify check.name (if maybe True isOn group then Just Hint else Nothing)]
        , severity /= Ignore
        ]
    , nixErrors = fromMaybe Error (classify nixError (Just Error))
    }
  where
    isOn group = group `elem` alsoOn || Map.lookup group groups == Just True
    groups = Map.fromList config.groups
    rules = [rule | rule <- config.rules, maybe True (any (`covers` path)) rule.within]
    -- Nothing is for a check that's off.
    classify name initial = foldl' (apply name) initial rules
    apply name before rule
      | null rule.names = rule.severity <$ before
      | name `elem` rule.names = Just rule.severity
      | otherwise = before

-- | Whether the pattern is for the file, or for a directory it's in.
covers :: FilePattern -> FilePath -> Bool
covers pattern' path = pattern' ?== path || (pattern' </> "**") ?== path

-- * Reading

-- | What reading a config gives: what's wrong and where, or the result.
type Parser = Either (Pos, Text)

-- | Reads a config, or says what's wrong with it. The path is for the message.
parseConfig :: FilePath -> LByteString -> Either Text Config
parseConfig path = first located . (first (second toText) . Y.decodeNode >=> foldMapM (\(Y.Doc root) -> parseItems root))
  where
    located (pos, why) = toText path <> ":" <> show pos.posLine <> ":" <> show (pos.posColumn + 1) <> ": " <> why

-- | The settings of a list, or a single one. An empty file has none.
parseItems :: Node Pos -> Parser Config
parseItems = \case
  Scalar _ SNull -> pure mempty
  node -> foldMapM parseItem (items node)

parseItem :: Node Pos -> Parser Config
parseItem node =
  fields node >>= \case
    [(pos, key, value)]
      | key == "arguments" -> (\arguments -> mempty{arguments}) <$> strings value
      | key == "group" -> (\group -> mempty{groups = [group]}) <$> parseGroup value
      | Just severity <- severityNamed key -> (\rule -> mempty{rules = [rule]}) <$> parseRule severity value
      | otherwise -> Left (pos, "Expected ignore, hint, suggest, warn, error, group or arguments, but got " <> key)
    several -> Left (nodePos node, "Expected one setting an item, but got " <> show (length several))

parseGroup :: Node Pos -> Parser (Group, Bool)
parseGroup node = do
  given <- onlyFields ["name", "enabled"] node
  nameNode <- maybe (Left (nodePos node, "Expected the name of the group")) pure (Map.lookup "name" given)
  name <- string nameNode
  group <- maybe (Left (nodePos nameNode, unknown "group" name (map groupName groups))) pure (find ((== name) . groupName) groups)
  enabled <- maybe (pure True) bool' (Map.lookup "enabled" given)
  pure (group, enabled)
  where
    groups :: [Group]
    groups = universe
    bool' :: Node Pos -> Parser Bool
    bool' = \case
      Scalar _ (SBool b) -> pure b
      other -> Left (nodePos other, "Expected true or false")

parseRule :: Severity -> Node Pos -> Parser Rule
parseRule severity node = do
  given <- onlyFields ["name", "within"] node
  names <- foldMapM (traverse checkName . items) (Map.lookup "name" given)
  within <- traverse (fmap (map toPattern) . strings) (Map.lookup "within" given)
  pure Rule{..}
  where
    checkName nameNode = do
      name <- string nameNode
      first (nodePos nameNode,) (knownCheck name)
    toPattern (toString -> path) = case dropTrailingPathSeparator (normalise path) of
      "." -> "**"
      normal -> normal

-- | The name, if there's a check called that.
knownCheck :: Text -> Either Text Text
knownCheck name
  | name `elem` checkNames = Right name
  | otherwise = Left (unknown "check" name [known | known <- checkNames, T.toLower known == T.toLower name])

-- | As in hlint's config.
severityNamed :: Text -> Maybe Severity
severityNamed = \case
  "ignore" -> Just Ignore
  "hint" -> Just Hint
  "suggest" -> Just Hint
  "suggestion" -> Just Hint
  "warn" -> Just Warning
  "warning" -> Just Warning
  "error" -> Just Error
  _ -> Nothing

unknown :: Text -> Text -> [Text] -> Text
unknown kind name others = "There's no " <> kind <> " called " <> name <> (if null others then "" else ", did you mean " <> T.intercalate " or " others <> "?")

-- | The fields of a mapping, which has no others than the allowed ones.
onlyFields :: [Text] -> Node Pos -> Parser (Map Text (Node Pos))
onlyFields allowed node = do
  given <- fields node
  for_ given $ \(pos, key, _) ->
    unless (key `elem` allowed) $ Left (pos, "Expected " <> T.intercalate " or " allowed <> ", but got " <> key)
  pure (Map.fromList [(key, value) | (_, key, value) <- given])

fields :: Node Pos -> Parser [(Pos, Text, Node Pos)]
fields = \case
  Mapping _ _ mapping -> forM (Map.toList mapping) $ \(key, value) -> (nodePos key,,value) <$> string key
  Anchor _ _ node -> fields node
  node -> Left (nodePos node, "Expected fields, like {name: etaReduce}")

strings :: Node Pos -> Parser [Text]
strings = traverse string . items

string :: Node Pos -> Parser Text
string = \case
  Scalar _ (SStr text) -> pure text
  Anchor _ _ node -> string node
  node -> Left (nodePos node, "Expected a string")

-- | The items of a list and of the lists in it. Something else is the only item, so a list of one doesn't need the brackets.
items :: Node Pos -> [Node Pos]
items = \case
  Sequence _ _ nodes -> concatMap items nodes
  Anchor _ _ node -> items node
  node -> [node]

nodePos :: Node Pos -> Pos
nodePos = \case
  Scalar pos _ -> pos
  Mapping pos _ _ -> pos
  Sequence pos _ _ -> pos
  Anchor pos _ _ -> pos

-- * Finding

-- | The given config files, or without any the one 'findConfig' finds, with the directory its paths are relative to.
loadConfig :: [FilePath] -> IO (Either Text (FilePath, Config))
loadConfig given = do
  here <- canonicalizePath =<< getCurrentDirectory
  globals <- globalConfigs
  (root, files) <- if null given then maybe (here, []) (second one) <$> findConfig here globals else pure (here, given)
  configs <- forM files $ \file -> parseConfig file <$> readFileLBS file
  pure ((root,) . mconcat <$> sequence configs)

-- | Where a global config can be, best first: @nlint\/config.yaml@ in the user's XDG config directory,
-- @~\/.config@ unless @XDG_CONFIG_HOME@ is set, and then in the system's, of @XDG_CONFIG_DIRS@.
globalConfigs :: IO [FilePath]
globalConfigs = do
  -- Not every user has a home directory, like in a sandbox.
  user <- rightToMaybe <$> try @IOException (getXdgDirectory XdgConfig "")
  system <- getXdgDirectoryList XdgConfigDirs
  pure [dir </> "nlint" </> "config.yaml" | dir <- maybeToList user <> system]

-- | The config for a directory: the first @.nlint.yaml@ in it and the directories above it, or else the first
-- of the global ones there is. With it is the directory its paths are relative to: its own, or for a global one the given one.
findConfig :: FilePath -> [FilePath] -> IO (Maybe (FilePath, FilePath))
findConfig here globals = findM (doesFileExist . snd) ([(dir, dir </> ".nlint.yaml") | dir <- ancestors here] <> map (here,) globals)
  where
    ancestors dir = let up = takeDirectory dir in dir : if up == dir then [] else ancestors up
    findM p = \case
      [] -> pure Nothing
      x : rest -> ifM (p x) (pure (Just x)) (findM p rest)

-- | The path of the file from the directory, which has to be canonical. Outside of it, that's its absolute path.
relativeTo :: FilePath -> FilePath -> IO FilePath
relativeTo root file = do
  -- The file itself can be a symlink, and is called what the link is.
  dir <- canonicalizePath (takeDirectory file)
  pure (makeRelative root (dir </> takeFileName file))

-- | A config to start from, which ignores the checks with ideas, given with how many.
defaultYaml :: Map Text Int -> Text
defaultYaml found =
  T.unlines
    $ [ "# nlint configuration file"
      , "# https://github.com/saygo-png/nlint"
      , "#"
      , "# Goes in the root of a repository as .nlint.yaml, or in ~/.config/nlint/config.yaml"
      , "# for repositories without one. Later settings override earlier ones."
      , ""
      ]
    <> ( if null found
           then []
           else
             "# Checks your code currently has ideas for"
               : ["- ignore: {name: " <> name <> "} # " <> show count <> (if count == 1 then " idea" else " ideas") | (name, count) <- Map.toList found]
                 <> [""]
       )
    <> [ "# Specify additional command line arguments"
       , "# - arguments: [--json]"
       , ""
       , "# Turn on the checks for nixpkgs and NixOS modules, or for nixvim configurations"
       , "# - group: {name: nixpkgs, enabled: true}"
       , "# - group: {name: nixvim, enabled: true}"
       , ""
       , "# Ignore some checks, which are named as in the output"
       , "# - ignore: {name: etaReduce}"
       , "# - ignore: {name: [unusedArg, emptyPattern], within: [tests, \"**/generated.nix\"]}"
       , "# - ignore: {within: vendor}"
       , ""
       , "# Change how severe a check is: hint, warn or error"
       , "# - error: {name: unusedLetBind}"
       , ""
       , "# Only run the checks you pick"
       , "# - ignore: {}"
       , "# - warn: {name: [unusedLetBind, uselessParens]}"
       ]
