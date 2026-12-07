module Generation.SampleTypeSpec where

import Codec.CBOR.Cuddle.CDDL (Name)
import Coverage.Obligations.SpecRule (eraRoot, specRuleNames)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Generation.EraSpec (Era (..), renderEra)
import Generation.SampleType
import Test.Hspec

spec = describe "The directory of a rule" $ do
  it "keeps a rule name made of letters and digits" $
    ruleDirectoryName "block" `shouldBe` "block"

  it "writes an underscore as a hyphen" $
    ruleDirectoryName "addr_keyhash" `shouldBe` "addr-keyhash"

  it "drops the punctuation of a generic rule" $ do
    ruleDirectoryName "%constr<plutus_data>" `shouldBe` "constr-plutus-data"
    ruleDirectoryName "%multiasset<positive_coin>" `shouldBe` "multiasset-positive-coin"

  it "finds the rule of a directory" $
    lookupDirectory (indexOf ["block", "%constr<plutus_data>"]) "constr-plutus-data"
      `shouldBe` Right "%constr<plutus_data>"

  it "refuses a directory that two rules share" $
    lookupDirectory (indexOf ["addr_keyhash", "addr-keyhash"]) "addr-keyhash" `shouldSatisfy` isLeft

  it "refuses a directory that no rule has" $
    lookupDirectory (indexOf ["block"]) "header" `shouldSatisfy` isLeft

  for_ [Conway, Dijkstra] $ \era -> do
    let names = either error specRuleNames (eraRoot (renderEra era))

    it ("gives every rule of the " <> show era <> " specification a name that every file system accepts") $
      filter (not . isPortable) (map ruleDirectoryName names) `shouldBe` []

    it ("gives every rule of the " <> show era <> " specification its own directory") $
      Map.keys (Map.filter ((> 1) . length) (directoryIndexEntries (indexOf names))) `shouldBe` []

-- * HELPERS

-- | An index of rules by their directory.
indexOf :: [Name] -> DirectoryIndex Name
indexOf = directoryIndex id

-- | Not empty, and only ASCII letters, digits, hyphens and dots.
isPortable :: RuleDirectory -> Bool
isPortable (RuleDirectory directory) = not (T.null directory) && T.all isPortableChar directory
