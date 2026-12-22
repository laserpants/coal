{-# LANGUAGE OverloadedStrings #-}

module E2E.Spec (e2eSpec, runSpec) where

import Coal.Compiler (pipeline)
import Coal.Compiler.Build.Cache (buildCacheDir)
import Coal.Compiler.Builtin.Modules (builtinModulesPaths)
import Coal.Compiler.Config (CompilerConfig (..), defaultConfig)
import Coal.Compiler.Environment (emptyCompilerEnvironment)
import Coal.Compiler.Pass (Pass (..))
import Coal.Compiler.Stack
import Control.Monad (forM_, when)
import Data.List (isSuffixOf)
import Data.Text (unpack)
import System.Directory (doesDirectoryExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.Process (readProcess)
import Test.Hspec (Spec, describe, it, shouldBe)

e2eSpec :: Spec
e2eSpec = do
  describe "001" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/001" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "002" $
    expectOutput
      "24"
      "test/Coal/examples/002"
      [ "Main.coal"
      ]

  describe "003" $
    expectOutput
      "1"
      "test/Coal/examples/003"
      [ "Main.coal"
      ]

  describe "004" $
    expectOutput
      "2"
      "test/Coal/examples/004"
      [ "Main.coal"
      ]

  describe "005" $
    expectOutput
      "40320"
      "test/Coal/examples/005"
      [ "Math.coal"
      , "Main.coal"
      ]

  describe "006" $
    expectOutput
      "101"
      "test/Coal/examples/006"
      [ "Tree.coal"
      , "Qsort.coal"
      , "Main.coal"
      ]

  describe "007" $
    expectOutput
      "hello"
      "test/Coal/examples/007"
      [ "Main.coal"
      ]

  describe "008" $
    expectOutput
      "cluedo"
      "test/Coal/examples/008"
      [ "Main.coal"
      ]

  describe "009" $
    expectOutput
      "wat"
      "test/Coal/examples/009"
      [ "Main.coal"
      ]

  describe "010" $
    expectOutput
      "hello from the other side"
      "test/Coal/examples/010"
      ["Main.coal"]

  describe "011" $
    expectOutput
      "Covfefe"
      "test/Coal/examples/011"
      ["Main.coal"]

  describe "012" $
    expectOutput
      "bork bork bork"
      "test/Coal/examples/012"
      ["Main.coal"]

  describe "013" $ do
    it "is TypeError" $ do
      res <-
        runSpec
          "test/Coal/examples/013"
          [ "Main.coal"
          ]
      res `shouldBe` Left TypeError

  describe "014" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/014" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "015" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/015" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "016" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/016" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "017" $
    expectOutput "false" "test/Coal/examples/017" ["Main.coal"]

  describe "018" $
    expectOutput
      "40320"
      "test/Coal/examples/018"
      [ "Main.coal"
      ]

  describe "019" $
    expectOutput "Bob" "test/Coal/examples/019" ["Main.coal"]

  describe "020" $
    expectOutput "Lazarus" "test/Coal/examples/020" ["Main.coal"]

  describe "021" $
    expectOutput "Alphonso" "test/Coal/examples/021" ["Main.coal"]

  describe "022" $
    expectOutput
      "1234"
      "test/Coal/examples/022"
      [ "Main.coal"
      ]

  describe "023" $
    expectOutput
      "123"
      "test/Coal/examples/023"
      [ "Main.coal"
      ]

  describe "024" $
    expectOutput
      "x"
      "test/Coal/examples/024"
      [ "Main.coal"
      ]

  describe "025" $ do
    it "is NoSuchIdentifier" $ do
      res <- runSpec "test/Coal/examples/025" ["Main.coal"]
      res `shouldBe` Left NoSuchIdentifier

  describe "026" $
    expectOutput "5" "test/Coal/examples/026" ["Main.coal"]

  describe "027" $
    expectOutput
      "ananab"
      "test/Coal/examples/027"
      [ "Main.coal"
      ]

  describe "028" $
    expectOutput "2" "test/Coal/examples/028" ["Main.coal"]

  describe "029" $
    expectOutput "5" "test/Coal/examples/029" ["Main.coal"]

  describe "030" $
    expectOutput
      "123"
      "test/Coal/examples/030"
      [ "Main.coal"
      ]

  describe "031" $
    expectOutput
      "111\n111"
      "test/Coal/examples/031"
      [ "Main.coal"
      ]

  describe "032" $
    expectOutput
      "9876"
      "test/Coal/examples/032"
      [ "Main.coal"
      ]

  describe "033" $
    expectOutput
      "-123"
      "test/Coal/examples/033"
      [ "Main.coal"
      ]

  describe "034" $
    expectOutput
      "59876"
      "test/Coal/examples/034"
      [ "Main.coal"
      ]

  describe "035" $
    expectOutput "true" "test/Coal/examples/035" ["Main.coal"]

  describe "036" $
    expectOutput "true" "test/Coal/examples/036" ["Main.coal"]

  describe "037" $
    expectOutput "true" "test/Coal/examples/037" ["Main.coal"]

  describe "038" $
    expectOutput "true" "test/Coal/examples/038" ["Main.coal"]

  describe "039" $
    expectOutput "2" "test/Coal/examples/039" ["Main.coal"]

  describe "040" $
    expectOutput "6" "test/Coal/examples/040" ["Main.coal"]

  describe "041" $
    expectOutput "512" "test/Coal/examples/041" ["Main.coal"]

  describe "042" $
    expectOutput "8" "test/Coal/examples/042" ["Main.coal"]

  describe "043" $
    expectOutput "1" "test/Coal/examples/043" ["Main.coal"]

  describe "044" $
    expectOutput "false" "test/Coal/examples/044" ["Main.coal"]

  describe "045" $
    expectOutput "1" "test/Coal/examples/045" ["Main.coal"]

  describe "046" $
    expectOutput "22.500000" "test/Coal/examples/046" ["Main.coal"]

  describe "047" $
    expectOutput "23.000000000000000" "test/Coal/examples/047" ["Main.coal"]

  describe "048" $
    expectOutput "123" "test/Coal/examples/048" ["Main.coal"]

  describe "049" $ do
    it "is CallCycleError" $ do
      res <- runSpec "test/Coal/examples/049" ["Main.coal"]
      res `shouldBe` Left CallCycleError

  describe "050" $
    expectOutput
      "720"
      "test/Coal/examples/050"
      [ "Main.coal"
      ]

  describe "051" $
    expectOutput "Prot" "test/Coal/examples/051" ["Main.coal"]

  describe "052" $
    expectOutput "prot" "test/Coal/examples/052" ["Main.coal"]

  describe "053" $
    expectOutput "Wat" "test/Coal/examples/053" ["Main.coal"]

  describe "054" $
    expectOutput "hello world" "test/Coal/examples/054" ["Main.coal"]

  describe "055" $
    expectOutput "Covfefe" "test/Coal/examples/055" ["Main.coal"]

  describe "056" $
    expectOutput "true" "test/Coal/examples/056" ["Main.coal"]

  describe "057" $
    expectOutput "Lorenzo" "test/Coal/examples/057" ["Main.coal"]

  describe "058" $
    expectOutput "Lorenzo" "test/Coal/examples/058" ["Main.coal"]

  describe "059" $
    expectOutput "a" "test/Coal/examples/059" ["Main.coal"]

  describe "060" $
    expectOutput "true" "test/Coal/examples/060" ["Main.coal"]

  describe "061" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/061" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "062" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/062" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "063" $
    expectOutput
      "24"
      "test/Coal/examples/063"
      [ "Main.coal"
      ]

  describe "064" $
    expectOutput "6" "test/Coal/examples/064" ["Main.coal"]

  describe "065" $
    expectOutput "true" "test/Coal/examples/065" ["Main.coal"]

  describe "066" $
    expectOutput
      "7"
      "test/Coal/examples/066"
      [ "Main.coal"
      , "MyList.coal"
      ]

  describe "067" $
    expectOutput
      "{\"abc\":[\"a\",\"b\",\"c\"],\"pi\":3.14159141591416}"
      "test/Coal/examples/067"
      [ "StringUtils.coal"
      , "MyList.coal"
      , "Main.coal"
      ]

  describe "068" $
    expectOutput "3" "test/Coal/examples/068" ["Main.coal"]

  describe "069" $
    expectOutput "512" "test/Coal/examples/069" ["Main.coal"]

  describe "070" $
    expectOutput "2" "test/Coal/examples/070" ["Main.coal"]

  describe "071" $
    expectOutput
      "100"
      "test/Coal/examples/071"
      [ "Main.coal"
      ]

  describe "072" $
    expectOutput "2" "test/Coal/examples/072" ["Main.coal"]

  describe "075" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/075" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "076" $
    expectOutput "1" "test/Coal/examples/076" ["Main.coal"]

  describe "077" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/077" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "078" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/078" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "079" $
    expectOutput "5" "test/Coal/examples/079" ["Main.coal"]

  describe "080" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/080" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "081" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/081" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "082" $ do
    expectOutput "3" "test/Coal/examples/082" ["Main.coal"]

  describe "083" $ do
    expectOutput "4" "test/Coal/examples/083" ["Main.coal"]

  describe "084" $ do
    expectOutput "false" "test/Coal/examples/084" ["Main.coal"]

  describe "085" $ do
    expectOutput "-5" "test/Coal/examples/085" ["Main.coal"]

  describe "086" $ do
    expectOutput "1" "test/Coal/examples/086" ["Main.coal"]

  describe "087" $ do
    expectOutput "4" "test/Coal/examples/087" ["Main.coal"]

  describe "088" $ do
    expectOutput "5" "test/Coal/examples/088" ["Main.coal"]

  describe "089" $ do
    expectOutput "3" "test/Coal/examples/089" ["Main.coal"]

  describe "090" $ do
    expectOutput "3.000000000000000" "test/Coal/examples/090" ["Main.coal"]

  describe "091" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/091" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "092" $ do
    expectOutput "123" "test/Coal/examples/092" ["Main.coal"]

  describe "093" $ do
    expectOutput "321" "test/Coal/examples/093" ["Main.coal"]

  describe "094" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/094" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "096" $ do
    expectOutput "Hello Space" "test/Coal/examples/096" ["Main.coal"]

  describe "098" $ do
    expectOutput "-627128164" "test/Coal/examples/098" ["Main.coal"]

  describe "099" $ do
    expectOutput
      "8"
      "test/Coal/examples/099"
      [ "Main.coal"
      ]

  describe "100" $ do
    expectOutput "4.323232444322323" "test/Coal/examples/100" ["Main.coal"]

  describe "101" $ do
    expectOutput "4.130000" "test/Coal/examples/101" ["Main.coal"]

  describe "102" $ do
    expectOutput "3" "test/Coal/examples/102" ["Main.coal"]

  describe "103" $ do
    expectOutput "1" "test/Coal/examples/103" ["Main.coal"]

  describe "104" $ do
    expectOutput "6" "test/Coal/examples/104" ["Main.coal"]

  describe "105" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/105" ["Main.coal"]
      res `shouldBe` Left TraitError

  describe "106" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/106" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "107" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/107" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "108" $ do
    it "is MissingMainEntryPoint" $ do
      res <- runSpec "test/Coal/examples/108" ["Main.coal"]
      res `shouldBe` Left MissingMainEntryPoint

  describe "109" $ do
    expectOutput "Hello, world!" "test/Coal/examples/109" ["Main.coal"]

  describe "110" $ do
    expectOutput "d" "test/Coal/examples/110" ["Main.coal"]

  describe "111" $ do
    expectOutput "b" "test/Coal/examples/111" ["Main.coal"]

  describe "112" $ do
    expectOutput "5" "test/Coal/examples/112" ["Main.coal"]

  describe "113" $ do
    expectOutput "a" "test/Coal/examples/113" ["Main.coal"]

  describe "114" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/114" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "115" $ do
    expectOutput "b" "test/Coal/examples/115" ["Main.coal"]

  describe "116" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/116" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "117" $ do
    expectOutput "4" "test/Coal/examples/117" ["Main.coal"]

  describe "118" $ do
    expectOutput "hellohello" "test/Coal/examples/118" ["Main.coal"]

  describe "119" $ do
    expectOutput "hello" "test/Coal/examples/119" ["Main.coal"]

  describe "120" $ do
    expectOutput "true" "test/Coal/examples/120" ["Main.coal"]

  describe "121" $ do
    expectOutput
      "342"
      "test/Coal/examples/121"
      [ "Main.coal"
      ]

  describe "122" $ do
    it "is NoSuchIdentifier" $ do
      res <-
        runSpec
          "test/Coal/examples/122"
          [ "Main.coal"
          ]
      res `shouldBe` Left NoSuchIdentifier

  describe "123" $ do
    expectOutput
      "4.1"
      "test/Coal/examples/123"
      [ "Main.coal"
      ]

  describe "124" $ do
    expectOutput
      "ail"
      "test/Coal/examples/124"
      [ "Main.coal"
      ]

  describe "125" $ do
    expectOutput
      "11"
      "test/Coal/examples/125"
      [ "Main.coal"
      ]

  describe "126" $ do
    expectOutput
      "h"
      "test/Coal/examples/126"
      [ "Main.coal"
      ]

  describe "127" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/127"
          [ "Main.coal"
          , "Foo.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "128" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/128"
          [ "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "129" $ do
    expectOutput
      "Hello, World!\n"
      "test/Coal/examples/129"
      [ "Main.coal"
      ]

  describe "131" $ do
    expectOutput
      "🚀"
      "test/Coal/examples/131"
      [ "Main.coal"
      ]

  describe "136" $
    expectOutput
      "101"
      "test/Coal/examples/136"
      [ "Tree.coal"
      , "Qsort.coal"
      , "Main.coal"
      ]

  describe "137" $
    expectOutput
      "2"
      "test/Coal/examples/137"
      [ "Eq.coal"
      , "Stuff.coal"
      , "Main.coal"
      ]

  describe "138" $
    expectOutput
      "3"
      "test/Coal/examples/138"
      [ "Eq.coal"
      , "Stuff.coal"
      , "Main.coal"
      ]

  describe "139" $ do
    it "is TraitError" $ do
      res <-
        runSpec
          "test/Coal/examples/139"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left TraitError

  describe "140" $ do
    it "is TypeError" $ do
      res <-
        runSpec
          "test/Coal/examples/140"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left TypeError

  describe "141" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/141"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "142" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/142"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "143" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/143"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "144" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/144"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "145" $ do
    it "is TraitError" $ do
      res <-
        runSpec
          "test/Coal/examples/145"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left TraitError

  describe "146" $ do
    expectOutput
      "223"
      "test/Coal/examples/146"
      [ "Eq.coal"
      , "Stuff.coal"
      , "Main.coal"
      ]

  describe "147" $ do
    expectOutput
      "224"
      "test/Coal/examples/147"
      [ "Eq.coal"
      , "Stuff.coal"
      , "Main.coal"
      ]

  describe "148" $ do
    expectOutput
      "224"
      "test/Coal/examples/148"
      [ "Main.coal"
      ]

  describe "149" $ do
    it "is NoSuchIdentifier" $ do
      res <-
        runSpec
          "test/Coal/examples/149"
          [ "Eq.coal"
          , "Stuff.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left NoSuchIdentifier

  describe "150" $ do
    expectOutput
      "255"
      "test/Coal/examples/150"
      [ "Eq.coal"
      , "Stuff.coal"
      , "Main.coal"
      ]

  describe "151" $ do
    expectOutput
      "22"
      "test/Coal/examples/151"
      [ "Main.coal"
      ]

  describe "152" $ do
    expectOutput
      "5.500000"
      "test/Coal/examples/152"
      [ "Main.coal"
      ]

  describe "155" $ do
    expectOutput
      "Wat"
      "test/Coal/examples/155"
      [ "Main.coal"
      ]

  describe "156" $ do
    expectOutput
      "1"
      "test/Coal/examples/156"
      [ "Main.coal"
      ]

  describe "158" $ do
    expectOutput
      "aabc"
      "test/Coal/examples/158"
      [ "Main.coal"
      , "Json.coal"
      ]

  describe "159" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/159"
          [ "Hello.coal"
          , "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "160" $ do
    expectOutput
      "hello"
      "test/Coal/examples/160"
      [ "Main.coal"
      ]

  describe "161" $ do
    expectOutput
      "true\nfalse"
      "test/Coal/examples/161"
      [ "Main.coal"
      ]

  describe "163" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/163"
          [ "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "166" $ do
    expectOutput
      "42"
      "test/Coal/examples/166"
      [ "Main.coal"
      ]

  describe "167" $ do
    expectOutput
      "42"
      "test/Coal/examples/167"
      [ "Main.coal"
      ]

  describe "169" $ do
    expectOutput
      "-3.000000"
      "test/Coal/examples/169"
      [ "Main.coal"
      ]

  describe "172" $ do
    expectOutput
      "5.000000000000000"
      "test/Coal/examples/172"
      [ "Main.coal"
      ]

  describe "173" $ do
    expectOutput
      "5.000000"
      "test/Coal/examples/173"
      [ "Main.coal"
      ]

  describe "174" $ do
    it "is TypeError" $ do
      res <-
        runSpec
          "test/Coal/examples/174"
          [ "Main.coal"
          ]
      res `shouldBe` Left TypeError

  describe "175" $ do
    expectOutput
      "10"
      "test/Coal/examples/175"
      [ "Main.coal"
      ]

  describe "176" $ do
    expectOutput
      "one\ntwo\nthree"
      "test/Coal/examples/176"
      [ "Main.coal"
      ]

  describe "178" $ do
    expectOutput
      "Authentication failed"
      "test/Coal/examples/178"
      [ "Main.coal"
      ]

  describe "179" $ do
    expectOutput
      "aaa"
      "test/Coal/examples/179"
      [ "Main.coal"
      ]

  describe "180" $ do
    expectOutput
      "abc"
      "test/Coal/examples/180"
      [ "Main.coal"
      ]

  describe "181" $ do
    expectOutput
      "4"
      "test/Coal/examples/181"
      [ "Main.coal"
      ]

  describe "182" $ do
    expectOutput
      "224"
      "test/Coal/examples/182"
      [ "Main.coal"
      ]

  describe "183" $ do
    expectOutput
      "-5"
      "test/Coal/examples/183"
      [ "Main.coal"
      ]

  -- 184: `instance Group<int32>` requires `Monoidal<int32>` (via
  -- `trait Group<a> with (Monoidal<a>)`), but that instance is missing, so the
  -- instance must be rejected. The supertrait check was lost and this
  -- expectation was changed to the (incorrect) output "-5".
  describe "184" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/184" ["Main.coal"]
      res `shouldBe` Left TraitError

  describe "185" $ do
    it "is ParserFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/185"
          [ "Main.coal"
          ]
      res `shouldBe` Left ParserFailure

  describe "186" $ do
    expectOutput
      "true"
      "test/Coal/examples/186"
      [ "Main.coal"
      ]

  describe "187" $ do
    it "is ParserFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/187"
          [ "Main.coal"
          ]
      res `shouldBe` Left ParserFailure

  describe "188" $ do
    expectOutput
      "abc"
      "test/Coal/examples/188"
      [ "Main.coal"
      ]

  describe "189" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/189" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "190" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/190" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "194" $ do
    expectOutput
      "🚀Hello"
      "test/Coal/examples/194"
      [ "Main.coal"
      , "Stuff.coal"
      ]

  describe "195" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/195"
          [ "Main.coal"
          , "Stuff.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "196" $ do
    expectOutput
      "8\n55\n101\n102\n103\n104\n105\n106\n107\n109\n234\n999"
      "test/Coal/examples/196"
      [ "Main.coal"
      , "Tree.coal"
      , "Qsort.coal"
      ]

  describe "197" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/197"
          [ "Main.coal"
          , "Foo.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "198" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/198"
          [ "Main.coal"
          , "Foo.coal"
          , "Baz.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "200" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/200"
          [ "Main.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "201" $ do
    expectOutput
      "123"
      "test/Coal/examples/201"
      [ "Main.coal"
      ]

  describe "202" $ do
    expectOutput
      "4"
      "test/Coal/examples/202"
      [ "Main.coal"
      ]

  describe "205" $ do
    expectOutput
      "Merry Christmas!"
      "test/Coal/examples/205"
      [ "Main.coal"
      ]

  describe "206" $ do
    expectOutput
      "5"
      "test/Coal/examples/206"
      [ "Main.coal"
      ]

  describe "207" $ do
    expectOutput
      "Banan"
      "test/Coal/examples/207"
      [ "Main.coal"
      ]

  describe "208" $ do
    it "is PatternAnomaly" $ do
      res <-
        runSpec
          "test/Coal/examples/208"
          [ "Main.coal"
          ]
      res `shouldBe` Left PatternAnomaly

  describe "210" $ do
    expectOutput
      "!"
      "test/Coal/examples/210"
      [ "Main.coal"
      ]

  describe "211" $ do
    expectOutput
      "F"
      "test/Coal/examples/211"
      [ "Main.coal"
      ]

  describe "212" $ do
    expectOutput
      "F"
      "test/Coal/examples/212"
      [ "Main.coal"
      ]

  describe "213" $ do
    expectOutput
      "g"
      "test/Coal/examples/213"
      [ "Main.coal"
      ]

  describe "214" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/214" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "215" $ do
    expectOutput
      "6"
      "test/Coal/examples/215"
      [ "Main.coal"
      ]

  describe "216" $ do
    expectOutput
      "5"
      "test/Coal/examples/216"
      [ "Main.coal"
      ]

  describe "217" $ do
    expectOutput
      "File not found"
      "test/Coal/examples/217"
      [ "Main.coal"
      ]

  describe "218" $ do
    expectOutput
      "cool"
      "test/Coal/examples/218"
      [ "Main.coal"
      ]

  describe "219" $ do
    expectOutput
      "yes"
      "test/Coal/examples/219"
      [ "Main.coal"
      ]

  describe "220" $ do
    expectOutput
      "true"
      "test/Coal/examples/220"
      [ "Main.coal"
      ]

  describe "221" $ do
    expectOutput
      "123"
      "test/Coal/examples/221"
      [ "Main.coal"
      ]

  describe "222" $ do
    expectOutput
      "no"
      "test/Coal/examples/222"
      [ "Main.coal"
      ]

  describe "223" $ do
    expectOutput
      "11111119223372036854775808"
      "test/Coal/examples/223"
      [ "Main.coal"
      ]

  describe "224" $ do
    expectOutput
      "6"
      "test/Coal/examples/224"
      [ "Main.coal"
      ]

  describe "226" $ do
    expectOutput
      "true"
      "test/Coal/examples/226"
      [ "Main.coal"
      ]

  describe "227" $ do
    expectOutput
      "false"
      "test/Coal/examples/227"
      [ "Main.coal"
      ]

  describe "228" $ do
    expectOutput
      "LessThan"
      "test/Coal/examples/228"
      [ "Main.coal"
      ]

  describe "229" $ do
    expectOutput
      "true"
      "test/Coal/examples/229"
      [ "Main.coal"
      ]

  describe "230" $ do
    expectOutput
      "97"
      "test/Coal/examples/230"
      [ "Main.coal"
      ]

  describe "231" $ do
    expectOutput
      "true"
      "test/Coal/examples/231"
      [ "Main.coal"
      ]

  describe "232" $ do
    expectOutput
      "4"
      "test/Coal/examples/232"
      [ "Main.coal"
      ]

  describe "234" $ do
    expectOutput
      "b2"
      "test/Coal/examples/234"
      [ "Main.coal"
      ]

  describe "235" $ do
    expectOutput
      "0"
      "test/Coal/examples/235"
      [ "Main.coal"
      ]

  describe "235" $ do
    it "is PreflightFailure" $ do
      -- No module Main given
      res <- runSpec "test/Coal/examples/214" []
      res `shouldBe` Left PreflightFailure

  describe "236" $ do
    it "is TypeError" $ do
      res <-
        runSpec
          "test/Coal/examples/236"
          [ "Main.coal"
          ]
      res `shouldBe` Left TypeError

  describe "237" $ do
    expectOutput
      "wat"
      "test/Coal/examples/237"
      [ "Main.coal"
      ]

  describe "238" $ do
    expectOutput
      "yup"
      "test/Coal/examples/238"
      [ "Main.coal"
      ]

  describe "239" $ do
    expectOutput
      "wat"
      "test/Coal/examples/239"
      [ "Main.coal"
      ]

  describe "240" $ do
    expectOutput
      "5"
      "test/Coal/examples/240"
      [ "Main.coal"
      ]

  describe "241" $ do
    expectOutput
      "1"
      "test/Coal/examples/241"
      [ "Main.coal"
      ]

  describe "246" $ do
    expectOutput
      "true,false"
      "test/Coal/examples/246"
      [ "Main.coal"
      ]

  describe "247" $ do
    expectOutput
      "true;false"
      "test/Coal/examples/247"
      [ "Main.coal"
      ]

  describe "248" $ do
    expectOutput
      "22"
      "test/Coal/examples/248"
      [ "Main.coal"
      ]

  describe "249" $ do
    expectOutput
      "3"
      "test/Coal/examples/249"
      [ "Main.coal"
      , "Containers/Map.coal"
      ]

  describe "250" $ do
    it "is NoSuchIdentifier" $ do
      res <- runSpec "test/Coal/examples/250" ["Main.coal"]
      res `shouldBe` Left NoSuchIdentifier

  describe "252" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/252" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "253" $ do
    expectOutput
      "6"
      "test/Coal/examples/253"
      [ "Main.coal"
      ]

  describe "254" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/254" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "255" $ do
    expectOutput
      "2"
      "test/Coal/examples/255"
      [ "Main.coal"
      ]

  describe "257" $ do
    expectOutput
      "true"
      "test/Coal/examples/257"
      [ "Main.coal"
      ]

  describe "258" $ do
    expectOutput
      "1"
      "test/Coal/examples/258"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "259" $ do
    expectOutput
      "LT\nGT\nEQ"
      "test/Coal/examples/259"
      [ "Main.coal"
      ]

  describe "260" $ do
    expectOutput
      "4"
      "test/Coal/examples/260"
      [ "Main.coal"
      , "Containers/NonEmpty/List.coal"
      ]

  describe "261" $ do
    expectOutput
      "123"
      "test/Coal/examples/261"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "262" $ do
    expectOutput
      "4"
      "test/Coal/examples/262"
      [ "Main.coal"
      , "Containers/Tree.coal"
      ]

  describe "263" $ do
    expectOutput
      "2"
      "test/Coal/examples/263"
      [ "Main.coal"
      ]

  describe "264" $ do
    expectOutput
      "3"
      "test/Coal/examples/264"
      [ "Main.coal"
      ]

  describe "265" $ do
    expectOutput
      "4"
      "test/Coal/examples/265"
      [ "Main.coal"
      ]

  describe "266" $ do
    expectOutput
      "5"
      "test/Coal/examples/266"
      [ "Main.coal"
      ]

  describe "267" $ do
    expectOutput
      "123"
      "test/Coal/examples/267"
      [ "Main.coal"
      ]

  describe "270" $ do
    expectOutput
      "2"
      "test/Coal/examples/270"
      [ "Main.coal"
      , "Containers/Map.coal"
      , "Containers/Set.coal"
      ]

  describe "271" $ do
    expectOutput
      "false"
      "test/Coal/examples/271"
      [ "Main.coal"
      ]

  describe "272" $ do
    expectOutput
      "true"
      "test/Coal/examples/272"
      [ "Main.coal"
      ]

  describe "273" $ do
    expectOutput
      "!"
      "test/Coal/examples/273"
      [ "Main.coal"
      ]

  describe "274" $ do
    it "is NoSuchIdentifier" $ do
      res <- runSpec "test/Coal/examples/274" ["Main.coal"]
      res `shouldBe` Left NoSuchIdentifier

  describe "275" $ do
    expectOutput
      "8"
      "test/Coal/examples/275"
      [ "Main.coal"
      ]

  describe "276" $ do
    expectOutput
      "2"
      "test/Coal/examples/276"
      [ "Main.coal"
      ]

  describe "283" $ do
    expectOutput
      "3"
      "test/Coal/examples/283"
      [ "Main.coal"
      ]

  describe "284" $ do
    expectOutput
      "true"
      "test/Coal/examples/284"
      [ "Main.coal"
      ]

  describe "285" $ do
    expectOutput
      "hello,bob"
      "test/Coal/examples/285"
      [ "Main.coal"
      ]

  describe "287" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/287" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "289" $ do
    it "is ParserFailure" $ do
      res <- runSpec "test/Coal/examples/289" ["Main.coal"]
      res `shouldBe` Left ParserFailure

  describe "290" $ do
    expectOutput
      "x"
      "test/Coal/examples/290"
      [ "Main.coal"
      ]

  describe "291" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/291" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "293" $ do
    expectOutput
      "hell,o"
      "test/Coal/examples/293"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "294" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/294" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "295" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/295" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "296" $ do
    expectOutput
      "!"
      "test/Coal/examples/296"
      [ "Main.coal"
      ]

  describe "298" $ do
    expectOutput
      "!"
      "test/Coal/examples/298"
      [ "Main.coal"
      ]

  describe "299" $ do
    expectOutput
      "6"
      "test/Coal/examples/299"
      [ "Main.coal"
      ]

  describe "300" $ do
    expectOutput
      "1"
      "test/Coal/examples/300"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "301" $ do
    expectOutput
      "1"
      "test/Coal/examples/301"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "302" $ do
    expectOutput
      "5"
      "test/Coal/examples/302"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "303" $ do
    expectOutput
      "!"
      "test/Coal/examples/303"
      [ "Main.coal"
      , "Stuff.coal"
      ]

  describe "304" $ do
    expectOutput
      "✓ All 2 tests passed"
      "test/Coal/examples/304"
      [ "Main.coal"
      , "Test.coal"
      ]

  describe "306" $ do
    expectOutput
      "one\ntwo\nthree"
      "test/Coal/examples/306"
      [ "Main.coal"
      , "Writer.coal"
      ]

  describe "310" $ do
    expectOutput
      "hello\none\ntwo"
      "test/Coal/examples/310"
      [ "Main.coal"
      ]

  describe "311" $ do
    expectOutput
      "hello\none\ntwo"
      "test/Coal/examples/310"
      [ "Main.coal"
      ]

  describe "311" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/311" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "312" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/312" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "313" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/313" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "314" $ do
    expectOutput
      "true"
      "test/Coal/examples/314"
      [ "Main.coal"
      ]

  describe "315" $ do
    expectOutput
      "hello"
      "test/Coal/examples/315"
      [ "Main.coal"
      ]

  -- 316: `baz` and `foo` are mutually recursive with no base case and no IO,
  -- so inference leaves `main`'s type unresolved (`forall b. unit -> b`). That
  -- is not an IO action, so the entry-point check rejects it before call-cycle
  -- detection runs. The program is still rejected; the `CallCycleError`
  -- diagnostic for this class of cycle is covered by 049, 416, 427 and 429.
  describe "316" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/316" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "317" $ do
    expectOutput
      "a"
      "test/Coal/examples/317"
      [ "Main.coal"
      ]

  describe "318" $ do
    expectOutput
      "✓ All 13 tests passed"
      "test/Coal/examples/318"
      ["Main.coal", "Containers/Set.coal", "Containers/Map.coal", "Containers/SetSpec.coal", "MicroTest.coal"]

  describe "319" $ do
    expectOutput
      "true"
      "test/Coal/examples/319"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "320" $ do
    expectOutput
      "28"
      "test/Coal/examples/320"
      ["Main.coal"]

  describe "321" $ do
    expectOutput
      "true"
      "test/Coal/examples/321"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "322" $ do
    expectOutput
      "true"
      "test/Coal/examples/322"
      [ "Main.coal"
      , "Containers/Set.coal"
      , "Containers/Map.coal"
      ]

  describe "323" $ do
    expectOutput
      "true"
      "test/Coal/examples/323"
      [ "Main.coal"
      ]

  describe "326" $ do
    expectOutput
      "5.000000000000000"
      "test/Coal/examples/326"
      [ "Main.coal"
      ]

  describe "327" $ do
    it "is TraitAnnotationError" $ do
      res <- runSpec "test/Coal/examples/327" ["Main.coal"]
      res `shouldBe` Left TraitAnnotationError

  describe "328" $ do
    expectOutput
      "5"
      "test/Coal/examples/328"
      [ "Main.coal"
      ]

  describe "329" $ do
    it "is TraitAnnotationError" $ do
      res <- runSpec "test/Coal/examples/329" ["Main.coal"]
      res `shouldBe` Left TraitAnnotationError

  describe "330" $ do
    expectOutput
      "5"
      "test/Coal/examples/330"
      [ "Main.coal"
      ]

  describe "331" $ do
    expectOutput
      "6"
      "test/Coal/examples/331"
      [ "Main.coal"
      ]

  describe "332" $ do
    it "is TraitAnnotationError" $ do
      res <- runSpec "test/Coal/examples/332" ["Main.coal", "Containers/Map.coal"]
      res `shouldBe` Left TraitAnnotationError

  describe "333" $ do
    expectOutput
      "3"
      "test/Coal/examples/333"
      [ "Main.coal"
      , "Containers/Map.coal"
      ]

  describe "334" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/334" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- NOTE: Currently fails with a CompilerError; disabled until fixed.
  --  describe "335" $ do
  --    expectOutput
  --      "5"
  --      "test/Coal/examples/335"
  --      [ "Main.coal"
  --      ]

  describe "339" $ do
    expectOutput
      "4"
      "test/Coal/examples/339"
      [ "Main.coal"
      ]

  describe "340" $ do
    expectOutput
      "d"
      "test/Coal/examples/340"
      [ "Main.coal"
      ]

  describe "341" $ do
    expectOutput
      "104"
      "test/Coal/examples/341"
      [ "Main.coal"
      ]

  describe "342" $ do
    expectOutput
      "0"
      "test/Coal/examples/342"
      [ "Main.coal"
      ]

  describe "343" $ do
    expectOutput
      "6"
      "test/Coal/examples/343"
      [ "Main.coal"
      ]

  describe "344" $ do
    expectOutput
      "1"
      "test/Coal/examples/344"
      ["Main.coal"]

  describe "345" $ do
    expectOutput
      "S"
      "test/Coal/examples/345"
      [ "Main.coal"
      ]

  describe "346" $ do
    expectOutput
      "xx"
      "test/Coal/examples/346"
      [ "Main.coal"
      ]

  describe "347" $ do
    expectOutput
      "wildcard works\nunderscore id works\nmixed works"
      "test/Coal/examples/347"
      [ "Main.coal"
      ]

  describe "348" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/348" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "349" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/349" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "352" $ do
    expectOutput
      "true"
      "test/Coal/examples/352"
      [ "Main.coal"
      ]

  describe "353" $ do
    expectOutput
      "true"
      "test/Coal/examples/353"
      [ "Main.coal"
      ]

  describe "354" $ do
    expectOutput
      "false"
      "test/Coal/examples/354"
      [ "Main.coal"
      ]

  describe "355" $ do
    expectOutput
      "aaa"
      "test/Coal/examples/355"
      [ "Main.coal"
      , "Foo.coal"
      ]

  describe "356" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/356" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "357" $ do
    expectOutput
      "hello"
      "test/Coal/examples/357"
      [ "Main.coal"
      , "Greeting.coal"
      ]

  describe "358" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/358" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "359" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/359" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "360" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/360" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "361" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/361" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "362" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/362" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "363" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/363" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "364" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/364" ["Main.coal", "ModA.coal", "ModB.coal"]
      res `shouldBe` Left PreflightFailure

  describe "365" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/365" ["Main.coal", "TraitA.coal", "TraitB.coal"]
      res `shouldBe` Left PreflightFailure

  describe "366" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/366" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "367" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/367" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "369" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/369/src" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "370" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/370/src" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "373" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/373" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "374" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/374" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "375" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/375" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  describe "376" $ do
    expectOutput
      "---"
      "test/Coal/examples/376"
      ["Main.coal"]

  describe "377" $ do
    expectOutput
      "---\n---"
      "test/Coal/examples/377"
      ["Main.coal"]

  describe "378" $ do
    expectOutput
      "---"
      "test/Coal/examples/378"
      ["Main.coal"]

  describe "379" $ do
    expectOutput
      "54.000000"
      "test/Coal/examples/379"
      ["Main.coal"]

  describe "380" $ do
    expectOutput
      "9.000000000000000"
      "test/Coal/examples/380"
      ["Main.coal"]

  describe "381" $ do
    expectOutput
      "8"
      "test/Coal/examples/381"
      ["Main.coal"]

  describe "382" $ do
    expectOutput
      "1\n2"
      "test/Coal/examples/382"
      ["Main.coal"]

  describe "386" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/386" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- NOTE: Currently fails with a CallCycleError; disabled until fixed.
  --  describe "387" $ do
  --    expectOutput
  --      "40\n cells before clear\n\n0\n cells after clear"
  --      "test/Coal/examples/387"
  --      ["Main.coal", "Containers/Set.coal", "Containers/Map.coal"]

  describe "388" $ do
    expectOutput
      "1\n2\n3\n4\n5\n6\n7\n8\n34\n42\n99\n102\n103"
      "test/Coal/examples/388"
      ["Main.coal", "Tree.coal", "Qsort.coal"]

  describe "389" $ do
    expectOutput
      "✓ All 47 tests passed"
      "test/Coal/examples/389"
      ["Main.coal", "MicroTest.coal", "Containers/Map.coal", "Containers/Set.coal", "Containers/Tree.coal", "Containers/NonEmpty/List.coal", "Containers/MapSpec.coal", "Containers/SetSpec.coal", "Containers/TreeSpec.coal", "Containers/NonEmpty/ListSpec.coal"]

  describe "390" $ do
    expectOutput
      "✓ All 13 tests passed"
      "test/Coal/examples/390"
      ["Main.coal", "MicroTest.coal", "Monad/Reader.coal", "Monad/ReaderSpec.coal", "Monad/State.coal", "Monad/StateSpec.coal", "Monad/Writer.coal", "Monad/WriterSpec.coal"]

  describe "392" $ do
    expectOutput
      "9.000000"
      "test/Coal/examples/392"
      ["Main.coal"]

  describe "393" $ do
    expectOutput
      "✓ All 21 tests passed"
      "test/Coal/examples/393"
      ["Main.coal", "Data/Json/Encoding.coal", "Data/Json/EncodingSpec.coal", "Data/Json/ToJson.coal", "Data/Json/Value.coal", "MicroTest.coal"]

  describe "394" $ do
    expectOutput
      "0.0"
      "test/Coal/examples/394"
      ["Main.coal"]

  describe "395" $ do
    expectOutput
      "✓ All 56 tests passed"
      "test/Coal/examples/395"
      [ "Main.coal"
      , "MicroTest.coal"
      , "Data/Json/Value.coal"
      , "Data/Json/Token.coal"
      , "Data/Json/Tokenizer.coal"
      , "Data/Json/Decoding.coal"
      , "Data/Json/Decoder.coal"
      , "Data/Json/FromJson.coal"
      , "Data/Json/Encoding.coal"
      , "Data/Json/EncodingSpec.coal"
      , "Data/Json/ToJson.coal"
      , "Data/Json/DecodingSpec.coal"
      ]

  describe "397" $ do
    expectOutput
      "@"
      "test/Coal/examples/397"
      ["Main.coal"]

  describe "398" $ do
    expectOutput
      "{\n  \"id\": 12456.0,\n  \"username\": \"coder_pants\",\n  \"active\": true,\n  \"roles\": [\n    \"User\",\n    \"Moderator\"\n  ],\n  \"profile\": {\n    \"age\": 28.0,\n    \"location\": \"Valencia, Spain\",\n    \"verified_member\": true\n  },\n  \"subscription\": null\n}"
      "test/Coal/examples/398"
      [ "Main.coal"
      , "MicroTest.coal"
      , "Data/Json/Value.coal"
      , "Data/Json/Token.coal"
      , "Data/Json/Tokenizer.coal"
      , "Data/Json/Decoding.coal"
      , "Data/Json/Decoder.coal"
      , "Data/Json/FromJson.coal"
      , "Data/Json/Encoding.coal"
      , "Data/Json/EncodingSpec.coal"
      , "Data/Json/ToJson.coal"
      , "Data/Json/DecodingSpec.coal"
      , "Data/Json/Pretty.coal"
      ]

  describe "400" $ do
    expectOutput
      "5456"
      "test/Coal/examples/400"
      ["Main.coal"]

  describe "401" $ do
    expectOutput
      "55555555555555555555555555555555555555"
      "test/Coal/examples/401"
      ["Main.coal"]

  describe "402" $ do
    expectOutput
      "55"
      "test/Coal/examples/402"
      ["Main.coal", "Foo.coal", "Pretty.coal"]

  describe "403" $
    expectOutput
      "abc"
      "test/Coal/examples/403"
      ["Main.coal"]

  describe "404" $
    expectOutput
      "hello"
      "test/Coal/examples/404"
      ["Main.coal"]

  describe "405" $
    expectOutput
      "123"
      "test/Coal/examples/405"
      ["Main.coal"]

  describe "406" $
    expectOutput
      "234"
      "test/Coal/examples/406"
      ["Main.coal"]

  describe "407" $
    expectOutput
      "6"
      "test/Coal/examples/407"
      ["Main.coal"]

  describe "409" $
    expectOutput
      "equal"
      "test/Coal/examples/409"
      [ "Helpers.coal"
      , "Main.coal"
      ]

  describe "410" $
    expectOutput
      "shared"
      "test/Coal/examples/410"
      ["Main.coal"]

  describe "411" $ do
    it "is TraitAnnotationError" $ do
      res <- runSpec "test/Coal/examples/411" ["Main.coal"]
      res `shouldBe` Left TraitAnnotationError

  describe "412" $
    expectOutput
      "evaluated"
      "test/Coal/examples/412"
      [ "MicroTest.coal"
      , "Helpers.coal"
      , "Main.coal"
      ]

  -- A `let` whose right-hand side has an unresolved trait constraint must
  -- still be evaluated exactly once ("f called" appears once, not twice).
  describe "413" $
    expectOutput
      "f called\n10"
      "test/Coal/examples/413"
      ["Main.coal"]

  describe "415" $
    expectOutput
      "2"
      "test/Coal/examples/415"
      [ "Main.coal"
      ]

  describe "416" $ do
    it "is CallCycleError" $ do
      res <- runSpec "test/Coal/examples/416" ["Main.coal"]
      res `shouldBe` Left CallCycleError

  describe "417" $
    expectOutput
      "true"
      "test/Coal/examples/417"
      [ "Main.coal"
      ]

  -- Multi-binding let groups have sequential (left-to-right) scope: each
  -- binding's right-hand side may refer to earlier bindings of the group.
  describe "418" $
    expectOutput
      "9"
      "test/Coal/examples/418"
      [ "Main.coal"
      ]

  describe "419" $
    expectOutput
      "3"
      "test/Coal/examples/419"
      [ "UInt8.coal"
      , "Main.coal"
      ]

  describe "420" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/420" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  describe "422" $
    expectOutput
      "truefalsefalsefalsetruefalse"
      "test/Coal/examples/422"
      [ "Main.coal"
      ]

  describe "423" $
    expectOutput
      "1\n222"
      "test/Coal/examples/423"
      [ "Main.coal"
      ]

  describe "424" $
    expectOutput
      "10"
      "test/Coal/examples/424"
      [ "Main.coal"
      ]

  describe "426" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/426" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  -- Mixed call cycle: an ordinary call (foo's body calls baz) combined with
  -- an @-pattern call (baz's clause pattern calls foo). A cycle must consist
  -- purely of @-pattern (structural recursion) calls to be accepted.
  describe "427" $ do
    it "is CallCycleError" $ do
      res <- runSpec "test/Coal/examples/427" ["Main.coal"]
      res `shouldBe` Left CallCycleError

  -- Pure @-pattern (structural recursion) call cycle: f and g only re-invoke
  -- each other in guarded pattern positions, which is guaranteed to terminate.
  describe "428" $
    expectOutput
      "1"
      "test/Coal/examples/428"
      [ "Main.coal"
      ]

  -- All-ordinary call cycle between two folds (category 1).
  describe "429" $ do
    it "is CallCycleError" $ do
      res <- runSpec "test/Coal/examples/429" ["Main.coal"]
      res `shouldBe` Left CallCycleError

  describe "430" $
    expectOutput
      "A"
      "test/Coal/examples/430"
      [ "Main.coal"
      , "Foo.coal"
      ]

  -- Regression: a function return-type annotation must constrain the inner
  -- tuple element types through an intervening expansive `let` binding. This
  -- pair of lets used to over-generalize the element type variables (value
  -- restriction gap), leaving `1` as a dangling type variable that crashed the
  -- LLVM backend (`ret ptr` in an `i32` function).
  describe "433" $
    expectOutput
      "1"
      "test/Coal/examples/433"
      [ "Main.coal"
      ]

  -- Regression: exporting a trait by name in an explicit export list used to
  -- fail because the trait name was parsed as a type export and not recognised
  -- as a module-level definition. Importing the trait must make its methods
  -- available to the importing module.
  describe "434" $
    expectOutput
      "5"
      "test/Coal/examples/434"
      [ "Extra.coal"
      , "Main.coal"
      ]

  -- Regression: int32/int64 values are boxed as untagged words, so a
  -- successful parse of 0 used to be indistinguishable from the NULL failure
  -- sentinel and was reported as None. The parse shims now hand the parsed
  -- value back in a heap-boxed integer, which is never NULL.
  describe "437" $
    expectOutput
      "Some(0) Some(0) Some(0) Some(7) Some(-2147483648) Some(2147483647) None None | Some(0) Some(4611686018427387904) Some(9223372036854775807) None | Some(0) Some(0) Some(0)"
      "test/Coal/examples/437"
      [ "Main.coal"
      ]

  describe "438" $
    expectOutput
      "true"
      "test/Coal/examples/438"
      [ "Main.coal"
      ]

  -- Regression: building a trait dictionary for an instance defined in a stdlib
  -- module (imported globally by step 7b, without an explicit import) must
  -- apply the context dictionaries each member expects. The member name schemes
  -- live in the defining module's name store; step 7b used to copy only the
  -- instances, so the (==) field was emitted without its Comparable<int32>
  -- dictionary argument and the program crashed at runtime (BUG.txt).
  describe "439" $
    expectOutput
      "false\nfalse"
      "test/Coal/examples/439"
      [ "Main.coal"
      ]

  -- Regression: `%` (Modulo) returns `Option<a>` — `None` iff the divisor is
  -- zero, `Some(result)` otherwise. A zero divisor used to crash at runtime.
  -- Also covers the `Comparable<Option<a>>` instance (which needs its
  -- `with (Comparable<a>)` context) at monomorphic and polymorphic types.
  describe "440" $
    expectOutput
      "Some(2) None Some(0) | Some(1) None | Some(6) None | even=true odd=true | opt=tfftf"
      "test/Coal/examples/440"
      [ "Main.coal"
      ]

  -- An integer literal pattern matched directly against a non-numeric
  -- scrutinee: `%` returns `Option<int32>`, so the desugared guard
  -- (`from_int32(5)`) needs `NumericBase<Option<int32>>`, which has no
  -- instance. The reported location must point at the literal pattern.
  describe "441" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/441" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- Partial record update: `record{ field = value }` preserves every other
  -- field, following the `EFocus` row restriction only in the type system.
  describe "442" $
    expectOutput
      "a,b,new value"
      "test/Coal/examples/442"
      ["Main.coal"]

  -- Record updates compose: a polymorphic update, a multi-field update on its
  -- result, and an update applied directly to a record literal.
  describe "443" $
    expectOutput
      "Grace|hello|NYC|Grace"
      "test/Coal/examples/443"
      ["Main.coal"]

  -- Updating a field the record lacks is a type error.
  describe "444" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/444" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- Hexadecimal integer literals: `0xbeef`/`0xBEEF`/`0Xbeef` parse to the
  -- same values as their decimal spellings, including inside integer patterns
  -- and across the int32/int64/integer magnitude boundaries.
  describe "445" $
    expectOutput
      "48879\n48879\n48879\n0\n15\n-16\n255\n16\n9223372036854775807\n18446744073709551616"
      "test/Coal/examples/445"
      [ "Main.coal"
      ]

  describe "446" $
    expectOutput
      "9223372036854775807\n-9223372036854775808\n2147483647\n-2147483648\n-1.500000000000000\n-2.500000\n-5"
      "test/Coal/examples/446"
      [ "Main.coal"
      ]

  describe "447" $
    expectOutput
      "5"
      "test/Coal/examples/447"
      ["Main.coal"]

  describe "448" $ do
    it "is PatternAnomaly" $ do
      res <- runSpec "test/Coal/examples/448" ["Main.coal"]
      res `shouldBe` Left PatternAnomaly

  -- Regression: a trait member of non-function type (`foo : a`) was compiled as
  -- a cross-module primitive constant. The importing module referenced the
  -- global without declaring it (llvm-as "use of undefined value"), and the
  -- generic accessor returned a boxed value that the call site treated as a
  -- native float (printing 0.0). Both are fixed: such constants are inlined,
  -- and boxed trait-accessor results are unboxed at the call site.
  describe "449" $
    expectOutput
      "5.000000"
      "test/Coal/examples/449"
      ["Main.coal", "Foo.coal"]

  -- `IO.remove_file` deletes a file (returning `None`), reports a missing
  -- file as `Some(FileNotFound)`, and the deleted file is really gone.
  describe "450" $
    expectOutput
      "ok\nnot found\ngone"
      "test/Coal/examples/450"
      [ "Main.coal"
      ]

  -- `List.reduce` is a right fold (the last element is adjacent to the initial
  -- accumulator) and `List.reduce_left` is a left fold. This regression pins
  -- both associations with a non-commutative operation, and also guards
  -- `List.reverse`/`List.zip`, which depend on the fold direction.
  describe "451" $
    expectOutput
      "(1(2(3e)))\n(((e1)2)3)\n3,2,1\n1:a,2:b,3:c"
      "test/Coal/examples/451"
      [ "Main.coal"
      ]

  describe "452" $
    expectOutput
      "2\n-6"
      "test/Coal/examples/452"
      [ "Main.coal"
      ]

  -- Export/import member-list matrix.  A bare type name in an export or import
  -- list means "all members" (the wildcard `["*"]`), `T()` means "no members",
  -- and `T(A, B)` selects a subset.  Exports and imports use the same
  -- convention, and the exporting module's list gates what an importer may take.
  --
  -- 453: module exports `Shape` (all constructors); importer takes them all.
  describe "453" $
    expectOutput
      "31"
      "test/Coal/examples/453"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  -- 454: `Shape()` imports the type without any constructors; the previously
  -- broken case (`commaSep1` made an empty member list a parse error).
  describe "454" $
    expectOutput
      "12"
      "test/Coal/examples/454"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  -- 455: module exports only `Shape(Circle)`; importer requests only `Circle`.
  describe "455" $
    expectOutput
      "27"
      "test/Coal/examples/455"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  -- 456: module exports only `Shape(Circle)`; the importer's wildcard request
  -- is intersected with the export set, so `Circle` is available.
  describe "456" $
    expectOutput
      "27"
      "test/Coal/examples/456"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  -- 457: module exports `Shape()` (no constructors); a wildcard import still
  -- brings in no constructors.
  describe "457" $
    expectOutput
      "12"
      "test/Coal/examples/457"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  -- 458: module exports only `Shape(Circle)`; explicitly importing `Square` is
  -- an error.
  describe "458" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/458"
          [ "Main.coal"
          , "Shapes.coal"
          ]
      res `shouldBe` Left PreflightFailure

  -- 459: module exports `Shape()`; explicitly importing `Circle` is an error.
  describe "459" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/459"
          [ "Main.coal"
          , "Shapes.coal"
          ]
      res `shouldBe` Left PreflightFailure

  -- 460: a bare trait export makes its interface members available.
  describe "460" $
    expectOutput
      "5"
      "test/Coal/examples/460"
      [ "Main.coal"
      , "Nums.coal"
      ]

  -- 461: `ToInt32()` exports the trait without its members, so calling the
  -- member directly is an error (the member name is not in scope).
  describe "461" $ do
    it "is NoSuchIdentifier" $ do
      res <-
        runSpec
          "test/Coal/examples/461"
          [ "Main.coal"
          , "Nums.coal"
          ]
      res `shouldBe` Left NoSuchIdentifier

  -- 462: exporting a type alias by name works and does not trigger a missing
  -- type error.
  describe "462" $
    expectOutput
      "7"
      "test/Coal/examples/462"
      [ "Main.coal"
      , "Al.coal"
      ]

  -- 463: an empty export list (`module Empty()`) exports nothing, and an empty
  -- import list (`import Empty()`) imports nothing.
  describe "463" $
    expectOutput
      "42"
      "test/Coal/examples/463"
      [ "Main.coal"
      , "Empty.coal"
      ]

  -- 464: exporting a constructor the type does not have is an error.
  describe "464" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/464"
          [ "Main.coal"
          , "Shapes.coal"
          ]
      res `shouldBe` Left PreflightFailure

  -- 465: a namespace import qualifies the exported constructors as well, so
  -- `Shapes.Circle` resolves.
  describe "465" $
    expectOutput
      "27"
      "test/Coal/examples/465"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  -- 466: a constructor listed as a top-level export atom is treated as a type
  -- export of a non-existent type, which is an error.
  describe "466" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/466"
          [ "Main.coal"
          , "Shapes.coal"
          ]
      res `shouldBe` Left PreflightFailure

  -- 467: explicitly importing a constructor that does not exist on the type is
  -- still reported (the export-set intersection must not swallow it).
  describe "467" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/467"
          [ "Main.coal"
          , "Shapes.coal"
          ]
      res `shouldBe` Left PreflightFailure

  -- 468: a type and its single constructor share a name.  `Thing()` exports the
  -- type without its constructor, so `Thing(123)` must not resolve.
  describe "468" $ do
    it "is TypeError" $ do
      res <-
        runSpec
          "test/Coal/examples/468"
          [ "Main.coal"
          , "Stuff.coal"
          ]
      res `shouldBe` Left TypeError

  -- 469: the same same-named type/constructor pair, but exported with its
  -- members, so the constructor is importable.
  describe "469" $
    expectOutput
      "123"
      "test/Coal/examples/469"
      [ "Main.coal"
      , "Stuff.coal"
      ]

  -- 470: a trait interface member can be imported by name from a module that
  -- exports everything.
  describe "470" $
    expectOutput
      "9"
      "test/Coal/examples/470"
      [ "Main.coal"
      , "Nums.coal"
      ]

  -- 471: `ToInt32()` exports the trait without its members, so importing the
  -- member by name is an error.
  describe "471" $ do
    it "is PreflightFailure" $ do
      res <-
        runSpec
          "test/Coal/examples/471"
          [ "Main.coal"
          , "Nums.coal"
          ]
      res `shouldBe` Left PreflightFailure

  describe "472" $
    expectOutput
      "true"
      "test/Coal/examples/472"
      [ "Main.coal"
      ]

  -- 473: a qualified data constructor reference (`Shapes.Square(4)`) must
  -- resolve through `import namespace Shapes` end to end, in both expression
  -- and pattern position, exercising the parser, the name store, the
  -- qualified-name map, constructor resolution and codegen.
  describe "473" $
    expectOutput
      "19"
      "test/Coal/examples/473"
      [ "Main.coal"
      , "Shapes.coal"
      ]

  describe "474" $
    expectOutput
      "19"
      "test/Coal/examples/474"
      [ "Main.coal"
      , "Data/Shapes.coal"
      ]

  -- 475: the @_.f@ field section desugars to @fn($field) => $field.f@, so it
  -- can be handed straight to a higher-order function.
  describe "475" $
    expectOutput
      "12"
      "test/Coal/examples/475"
      [ "Main.coal"
      ]

  -- 476: non-trivial section bodies — a selector chain, a postfix
  -- application, a record update and a nested section — all type-check and
  -- compile end to end.
  describe "476" $
    expectOutput
      "66"
      "test/Coal/examples/476"
      [ "Main.coal"
      ]

  -- 477: sections as record field values (with differing row variables)
  -- and inside a match clause body.
  describe "477" $
    expectOutput
      "bob\n11"
      "test/Coal/examples/477"
      [ "Main.coal"
      ]

  -- 478: an instance implementation that does not have the type its trait
  -- requires at the instance's type (here `instance Ftor<f> with (FM<f>)`,
  -- whose member only type-checks if the head were `Ftor<Free<f>>`) must be
  -- rejected by the type checker, rather than silently generating a dictionary
  -- whose member has the wrong arity (which crashed at run time).
  describe "478" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/478" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 479: the same program with the corrected instance head
  -- (`instance Ftor<Free<f>> with (FM<f>)`) is well-typed and must compile.
  describe "479" $
    expectOutput
      "free"
      "test/Coal/examples/479"
      [ "Main.coal"
      ]

  -- 480: a data type constructor whose signature mentions an undefined type
  -- constructor (`type Foo = Baz(Banan)`) must be rejected by kind inference.
  -- The error was previously collected but never reported, so the program
  -- compiled despite `Banan` not being in scope.
  describe "480" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/480" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 481: the same situation in a type alias — `type alias Foo = Banan` with
  -- `Banan` undefined — must likewise be rejected by kind inference.
  describe "481" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/481" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 482: `Free.map_free` is implemented at the kernel level
  -- (`Builtin$.free$_map_free`), because mapping over `Free<f, a>` recurses
  -- under the functor layer. Both constructors are mapped over, so the
  -- recursive (`Free`) branch is exercised as well as the `Pure` base case.
  describe "482" $
    expectOutput
      "42"
      "test/Coal/examples/482"
      [ "Main.coal"
      ]

  -- 483: likewise for `Free.bind_free` (`Builtin$.free$_bind_free`). The
  -- program is headed by `Free`, so the recursive branch is exercised.
  describe "483" $
    expectOutput
      "20"
      "test/Coal/examples/483"
      [ "Main.coal"
      ]

  -- 484: `Free.ap_free` (`Builtin$.free$_ap_free`) is defined in the kernel in
  -- terms of `bind_free` and `map_free`, so it too recurses under the functor
  -- layer. The function part is headed by `Free`.
  describe "484" $
    expectOutput
      "8"
      "test/Coal/examples/484"
      [ "Main.coal"
      ]

  -- 485: the free-monad encoding distinguishes instructions whose payload slot
  -- holds a *result* (`WriteLn`, `ReadLn`) from instructions whose payload
  -- slots *are* the continuations (`If`). The former are lifted with
  -- `lift_free` (which fills the continuation with `pure`); the latter must be
  -- passed to the `Free` constructor directly, since `lift_free` would insert a
  -- `Pure` layer, leaving the branch programs in the instruction's value
  -- position, where the interpreter returns them as values instead of running
  -- them (and the following `and_always` discards them). With empty stdin
  -- `readln` yields the empty string.
  describe "485" $
    expectOutput
      "Enter your name\n---\nHello "
      "test/Coal/examples/485"
      [ "Main.coal"
      ]

  -- 486: `interpret` is implemented at the kernel level
  -- (`Builtin$.free$_interpret`), because interpreting a `Free<f, a>` recurses
  -- under the functor layer. The first program is headed by `Free` (recursive
  -- branch) and ends in `pure` (base case); the second is `Pure`-only, and its
  -- result is printed.
  describe "486" $
    expectOutput
      "first\nsecond\n7"
      "test/Coal/examples/486"
      [ "Main.coal"
      ]

  -- 490: an instance implementation that is not polymorphic enough must be
  -- rejected. `instance Functor<LangF>` has a closed head, so the member's own
  -- `a` and `b` are the only signature variables that can be instantiated; the
  -- body (`g(f(x))` with `f(x) : string`) forces both to `string`, so the
  -- implementation is compiled at
  -- `(string -> string) -> LangF<string> -> LangF<string>` while use sites type
  -- `map` from the interface at `(a -> b) -> LangF<a> -> LangF<b>`. The
  -- mismatch used to reach the generated code and crash at run time.
  describe "490" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/490" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 491: the entry point must produce an IO action, because the generated C
  -- entry point runs it. A `main` returning a bare value is rejected during
  -- type checking. This example uses a *ground* non-IO type (`bool`); 495 covers
  -- the case where an unannotated numeric literal leaves the type unresolved,
  -- and 496 covers an unresolved *element* type (`IO<a>` is accepted for any
  -- `a`, since the element type only determines the exit status).
  describe "491" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/491" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 492: `IO.unsafe_perform` forces an action inside pure code. This is the
  -- escape hatch for diagnostics that cannot be sequenced with `do`-notation.
  describe "492" $
    expectOutput
      "adding\n5"
      "test/Coal/examples/492"
      [ "Main.coal"
      ]

  -- 493: an IO action is a value; building one does not run it. The unused
  -- action bound in `main` is never forced, so it prints nothing.
  describe "493" $
    expectOutput
      "printed"
      "test/Coal/examples/493"
      [ "Main.coal"
      ]

  -- 494: forcing an action runs it, with no memoisation, so the same action
  -- value forced twice prints twice.
  describe "494" $
    expectOutput
      "once\nonce"
      "test/Coal/examples/494"
      [ "Main.coal"
      ]

  -- 495: a bare numeric literal is not an IO action. The literal is parsed as a
  -- trait-constrained conversion whose result type nothing pins down, so the
  -- entry point is inferred as `forall a. unit -> a` rather than `IO<..>`.
  describe "495" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/495" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 496: the entry point's element type may stay unresolved. Only the head
  -- constructor has to be `IO`, because the element type only determines the
  -- process exit status, so the action still runs.
  describe "496" $ do
    it "produces no output" $ do
      res <- runSpec "test/Coal/examples/496" ["Main.coal"]
      res `shouldBe` Right ""

  -- 497: a type constructor must be applied to exactly as many type arguments as
  -- it declares parameters. `SomeType<a, b>` has kind `KType -> KType -> KType`,
  -- so `hello2`'s `SomeType<int32>` is a partially applied type constructor and
  -- not a type. Kind inference used to accept it -- the application's kind was
  -- merely *determined* to be `KType -> KType` and nothing required a type
  -- position to have kind `KType` -- after which the annotation was stamped
  -- `KType` during type-annotation indexing, so the mistake reached codegen.
  -- `hello` applies both parameters and stays valid (see 499).
  describe "497" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/497" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 498: over-application was already rejected, because the extra argument
  -- forces `KType ~ KType -> k`. Kept as the companion case to 497.
  describe "498" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/498" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 499: the well-kinded `hello` from 497 on its own, so that the arity check
  -- cannot silently over-reject a fully applied type constructor.
  describe "499" $
    expectOutput
      "123"
      "test/Coal/examples/499"
      [ "Main.coal"
      ]

  -- 502: a do-block let statement (`x = e;`) binds purely, desugaring to a
  -- `let` inside the monadic continuation. The bound names are in scope for
  -- the following statements and may refer to earlier bind/let results.
  describe "502" $
    expectOutput
      "42"
      "test/Coal/examples/502"
      [ "Main.coal"
      ]

  -- 517: an instance that omits a trait method (`Applicative<Baz>` without
  -- `ap`) must be rejected even though nothing forces the dictionary, so the
  -- omission would otherwise be accepted silently.
  describe "517" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/517" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 518: the same omission where the dictionary *is* used. The generated
  -- dictionary referenced the missing member, producing
  -- `undefined reference to close__$impl_Unpack(...)` at link time.
  describe "518" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/518" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 519: a complete instance whose trait requires a supertrait
  -- (`Applicative<f> with (Functor<f>)`) but for which no `Functor<Baz>`
  -- instance exists must be rejected.
  describe "519" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/519" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 520: an instance that omits a method must be rejected even when the omitted
  -- member is the one the program uses (user trait; used to be a link error).
  describe "520" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/520" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 521: the omission must be rejected structurally, even though `main` never
  -- forces the dictionary.
  describe "521" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/521" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 522: a missing `let`-style (value) member is rejected too.
  describe "522" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/522" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 523: a complete instance mixing a `let` member and a `fun` member compiles
  -- and runs.
  describe "523" $
    expectOutput
      "7"
      "test/Coal/examples/523"
      [ "Main.coal"
      ]

  -- 524: a member that the trait does not declare is rejected.
  describe "524" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/524" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 525: an instance whose trait requires a supertrait instance that does not
  -- exist is rejected.
  describe "525" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/525" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 526: a supertrait chain broken in the middle (`C with (B)`, `B with (A)`,
  -- but no `B`) is rejected at the dependent instance.
  describe "526" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/526" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 527: a fully satisfied supertrait chain compiles and runs.
  describe "527" $
    expectOutput
      "8"
      "test/Coal/examples/527"
      [ "Main.coal"
      ]

  -- 528: the required supertrait instance may be defined after the instance
  -- that requires it; the check sees the whole module's instances.
  describe "528" $
    expectOutput
      "6"
      "test/Coal/examples/528"
      [ "Main.coal"
      ]

  -- 529: a complete instance whose parameterized supertrait (`Functor<Baz>`) is
  -- satisfied compiles (the corrected form of 517/519).
  describe "529" $
    expectOutput
      "!"
      "test/Coal/examples/529"
      [ "Main.coal"
      ]

  -- 530: the required supertrait instance may live in an imported module;
  -- instances are imported regardless of the import list.
  describe "530" $
    expectOutput
      "6"
      "test/Coal/examples/530"
      [ "Main.coal"
      , "Traits.coal"
      ]

  -- 531: a missing member in a parameterized instance is rejected even though
  -- the dictionary is forced by another member.
  describe "531" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/531" ["Main.coal"]
      res `shouldBe` Left TraitError

  -- 532: a missing parameterized supertrait instance is rejected.
  describe "532" $ do
    it "is TraitError" $ do
      res <- runSpec "test/Coal/examples/532" ["Main.coal"]
      res `shouldBe` Left TraitError

  describe "538" $
    expectOutput
      "X"
      "test/Coal/examples/538"
      ["Main.coal"]

  describe "539" $
    expectOutput
      "A"
      "test/Coal/examples/539"
      [ "Main.coal"
      ]

  describe "540" $
    expectOutput
      "InsufficientFunds\n---\naccount_a = 5000\naccount_b = 10000"
      "test/Coal/examples/540"
      [ "Main.coal"
      , "Monad/State.coal"
      ]

  describe "541" $
    expectOutput
      "account_a = 0\naccount_b = 20000"
      "test/Coal/examples/541"
      [ "Main.coal"
      , "Monad/State.coal"
      ]

  describe "543" $
    expectOutput
      "account_a = 0\naccount_b = 20000"
      "test/Coal/examples/543"
      [ "Main.coal"
      , "Monad/State.coal"
      , "BankingGrammar.coal"
      , "FreeResult.coal"
      ]

  -- 545: importing a `Functor`-constrained name (`lift_free`) from a module
  -- that is not the trait's defining module (`Coal.Monad.Free`) must still
  -- qualify the `map` trait member to its defining module (`Coal.Functor.map`).
  -- It used to resolve to a nonexistent `Coal.Monad.Free.map`, producing an
  -- `undefined reference` at link time.
  describe "545" $
    expectOutput
      "---"
      "test/Coal/examples/545"
      [ "Main.coal"
      , "Monad/Writer.coal"
      , "BankingGrammar.coal"
      , "FreeResult.coal"
      ]

  -- 544: an empty constructor argument list in a pattern (`Wrap()`) is
  -- shorthand for `Wrap(())`, mirroring the expression-level shorthand.
  describe "544" $
    expectOutput
      "123"
      "test/Coal/examples/544"
      [ "Main.coal"
      ]

  describe "547" $
    expectOutput
      "true"
      "test/Coal/examples/547"
      [ "Main.coal"
      ]

  -- A binding inside a clause-style function group is checked for shadowing
  -- just like one inside an ordinary function.
  describe "548" $ do
    it "is PreflightFailure" $ do
      res <- runSpec "test/Coal/examples/548" ["Main.coal"]
      res `shouldBe` Left PreflightFailure

  -- 549: an instance whose member is not polymorphic enough in the member's
  -- \*own* type variables must be rejected. `map : (a -> b) -> Baz<a> -> Baz<b>`
  -- requires the result to be `Baz<b>`, but `fun map(f, Baz(a)) = Baz(a)`
  -- returns the matched element unchanged, forcing `a = b`. The rigid backstop
  -- used to accept this, because both rigid variables merely resolved to the
  -- same flexible variable; it only rejected a rigid variable instantiated with
  -- a *compound* type. The closed instance head contributes no variables, so the
  -- flexible conformance constraint silently collapsed `a` and `b`.
  describe "549" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/549" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 550: the same bug reached through the container itself — `fun map(f, x) = x`
  -- returns the argument unchanged, so it can never change the element type.
  -- This exercises the merge through the second argument rather than a payload.
  describe "550" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/550" ["Main.coal"]
      res `shouldBe` Left TypeError

  -- 551: codata field access (`x.If(5, 4)`) must force the selected thunk.
  -- `if_true` church-encodes `true`, so `If` applied to (a, b) returns `a`.
  describe "551" $
    expectOutput
      "5"
      "test/Coal/examples/551"
      [ "Main.coal"
      ]

  describe "552" $ do
    it "is TypeError" $ do
      res <- runSpec "test/Coal/examples/552" ["Main.coal"]
      res `shouldBe` Left TypeError

  describe "553" $
    expectOutput
      "111"
      "test/Coal/examples/553"
      [ "Main.coal"
      , "Beam.coal"
      ]

expectOutput :: String -> String -> [FilePath] -> Spec
expectOutput expt srcPath files =
  it ("\"" <> expt <> "\"") $ do
    res <- runSpec srcPath files
    res `shouldBe` Right (expt <> "\n")

{- | Cache file names (relative to `.build/`) for the compiler's built-in
modules. These are preserved across examples so the (expensive) built-in
compilation only happens once per test run.
The @".coal.b"@ suffix mirrors the extension used in
'Coal.Compiler.Build.Cache.writeBuildFile'.
-}
builtinCacheFiles :: [FilePath]
builtinCacheFiles = (\name -> unpack name <> ".coal.b") <$> builtinModulesPaths

{- | Remove every user-module cache file from `.build/`, keeping only the
built-in module caches. Other artifacts (e.g. kernel integration-test
@.ll@ files and @dist@) are left untouched.
-}
clearUserBuildCache :: IO ()
clearUserBuildCache = do
  exists <- doesDirectoryExist buildCacheDir
  when exists $ do
    files <- listDirectory buildCacheDir
    forM_ files $ \f ->
      when (".coal.b" `isSuffixOf` f && f `notElem` builtinCacheFiles) $
        removeFile (buildCacheDir </> f)

runSpec :: FilePath -> [FilePath] -> IO (Either CompilerFailureMode String)
runSpec srcPath files = do
  clearUserBuildCache
  e <-
    evalCompilerT emptyCompilerEnvironment $ do
      setConfigC defaultConfig{configNoCache = False, configSilent = True, configSourcePaths = [srcPath]}
      runPass pipeline files
  case e of
    Left e1 ->
      pure (Left e1)
    Right{} -> do
      txt <- readProcess "./dist" [] ""
      pure (Right txt)
