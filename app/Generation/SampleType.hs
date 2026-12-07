module Generation.SampleType where

import Codec.CBOR.Cuddle.CDDL (Name (..))
import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

-- | Type of sample. A sample produced by the generator or manually created then validated by a Haskell node decoder to
-- determine its final type
data SampleType = Valid | Zap Int | ManualValid | ManualInvalid
  deriving (Eq, Ord, Show)

data SampleCategory = Accept | Reject
  deriving (Eq, Ord, Show)

sampleCategory :: SampleType -> SampleCategory
sampleCategory Valid = Accept
sampleCategory (Zap _) = Reject
sampleCategory ManualValid = Accept
sampleCategory ManualInvalid = Reject

renderSampleCategory :: SampleCategory -> Text
renderSampleCategory = \case
  Reject -> "reject"
  Accept -> "accept"

instance ToJSON SampleCategory where
  toJSON = toJSON . renderSampleCategory

instance FromJSON SampleCategory where
  parseJSON = withText "category" $ \text ->
    maybe (fail ("unknown category: " <> toString text)) pure (find ((== text) . renderSampleCategory) [Accept, Reject])

-- | Directory of a sample, relative to its rule directory. Every sample directory is exactly one directory deep, so a
-- runner finds the whole dataset with a single recursive walk and reads the expectation off the directory name: a
-- sample under @valid@ or @manual-valid@ must decode, a sample under anything else must be rejected.
sampleDirectory :: SampleType -> Text
sampleDirectory Valid = "valid"
sampleDirectory (Zap level) = "invalid-zap-" <> show level
sampleDirectory ManualValid = "manual-valid"
sampleDirectory ManualInvalid = "manual-invalid"

-- | The @valid@ run fills severity zero as well, so both directories need to be created before a run starts
sampleTargetDirectories :: SampleType -> [Text]
sampleTargetDirectories sampleType =
  let destinations = if sampleType == Valid then [Valid, Zap 0] else [sampleType]
   in map sampleDirectory destinations

fromSampleDirectory :: Text -> Maybe SampleType
fromSampleDirectory "valid" = Just Valid
fromSampleDirectory "manual-valid" = Just ManualValid
fromSampleDirectory "manual-invalid" = Just ManualInvalid
fromSampleDirectory dir
  | Just suffix <- T.stripPrefix "invalid-zap-" dir =
      Zap <$> readMaybe (toString suffix)
  | otherwise =
      Nothing

-- | Every sample type a dataset can hold.
sampleTypes :: [SampleType]
sampleTypes = Valid : ManualValid : ManualInvalid : map Zap zapLevels

-- | The generated sample types
generatedSampleTypes :: [SampleType]
generatedSampleTypes = Valid : map Zap (filter (> 0) zapLevels)

-- | Severity zero is the non-mutated sample the decoder rejects; one to three are the mutations of increasing severity.
zapLevels :: [Int]
zapLevels = [0 .. 3]

-- | Sample types that are supposed to be decoded
isValid :: SampleType -> Bool
isValid Valid = True
isValid ManualValid = True
isValid _ = False

-- | Sample types that are not supposed to be decoded
isInvalid :: SampleType -> Bool
isInvalid = not . isValid

-- | Sample types that have been manually created
isManual :: SampleType -> Bool
isManual ManualValid = True
isManual ManualInvalid = True
isManual _ = False

-- | One sample of a rule: its type, which names its directory, and the name of its files without their suffix.
data SampleName = SampleName
  { sampleNameType :: SampleType,
    sampleNameStem :: Text
  }
  deriving (Eq, Ord, Show)

-- | The directory that holds the samples of a rule, relative to the corpus.
--
-- A rule name can hold characters that some file systems refuse in a path, such as @<@ and @>@ in
-- @%constr<plutus_data>@. The directory name keeps only ASCII letters, digits, @-@ and @.@, so a corpus can be checked
-- out on Windows, macOS and Linux alike.
newtype RuleDirectory = RuleDirectory {unRuleDirectory :: Text}
  deriving (Eq, Ord, Show, IsString)

-- | The directory of a rule: every run of other characters becomes one @-@, and none starts or ends the name, so
-- @%constr<plutus_data>@ becomes @constr-plutus-data@ and @addr_keyhash@ becomes @addr-keyhash@.
ruleDirectoryName :: Name -> RuleDirectory
ruleDirectoryName (Name rule) =
  RuleDirectory $ T.intercalate "-" $ filter (not . T.null) $ T.split (not . isPortableChar) rule

-- | Whether every file system accepts this character in a path name: an ASCII letter, a digit, @-@ or @.@.
isPortableChar :: Char -> Bool
isPortableChar c = isAsciiUpper c || isAsciiLower c || isDigit c || c == '-' || c == '.'

-- | Rules, or what stands for them, keyed by the directory of the rule, with the name of the rule.
--
-- Made once for a set of rules, so that finding the rule of a directory, or of each sample in it, is a lookup and does
-- not make the directory name of every rule again.
newtype DirectoryIndex a = DirectoryIndex {directoryIndexEntries :: Map RuleDirectory [(Name, a)]}

-- | Index values by the directory of their rule.
directoryIndex :: (a -> Name) -> [a] -> DirectoryIndex a
directoryIndex nameOf values =
  DirectoryIndex $ Map.fromListWith (flip (<>)) $ do
    value <- values
    let name = nameOf value
    pure (ruleDirectoryName name, [(name, value)])

-- | The rule whose samples this directory holds. Fails when no rule has this directory, or when two rules share it,
-- since the samples of one could then not be told from the samples of the other.
lookupDirectory :: DirectoryIndex a -> RuleDirectory -> Either Text a
lookupDirectory (DirectoryIndex index) directory = case Map.findWithDefault [] directory index of
  [(_, value)] -> Right value
  [] -> Left (quoted <> " is not the directory of a rule of the specification")
  shared -> Left (quoted <> " is the directory of several rules: " <> T.intercalate ", " (map (unName . fst) shared))
  where
    quoted = "'" <> unRuleDirectory directory <> "'"

-- | One sample of a corpus: the directory of its rule, and its name in the rule.
data SampleKey = SampleKey
  { sampleKeyDirectory :: RuleDirectory,
    sampleKeyName :: SampleName
  }
  deriving (Eq, Ord, Show)

-- | @\<rule directory\>\/\<sample type\>\/\<stem\>@, relative to the corpus, for example
-- @certificates/manual-invalid/bare-empty@. The results file and the waivers name a sample by this text.
renderSampleKey :: SampleKey -> Text
renderSampleKey (SampleKey (RuleDirectory rule) (SampleName kind stem)) =
  T.intercalate "/" [rule, sampleDirectory kind, stem]

-- | Read a key written by 'renderSampleKey'.
parseSampleKey :: Text -> Either Text SampleKey
parseSampleKey text = case T.splitOn "/" text of
  [rule, directory, stem]
    | not (T.null rule),
      not (T.null stem),
      Just kind <- fromSampleDirectory directory ->
        Right (SampleKey (RuleDirectory rule) (SampleName kind stem))
  _ -> Left ("not a sample: " <> text <> ", expected <rule directory>/<sample type>/<stem>")

instance ToJSON SampleKey where
  toJSON = toJSON . renderSampleKey

instance FromJSON SampleKey where
  parseJSON = withText "sample" (either (fail . toString) pure . parseSampleKey)
