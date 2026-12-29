module Main (main) where

import Test.Tasty

import MediaCopy.Domain.DirectoryHashTest qualified as DirectoryHashTest
import MediaCopy.Domain.HashFormatTest qualified as HashFormatTest
import MediaCopy.Domain.JobTest qualified as JobTest
import MediaCopy.Domain.PartTest qualified as PartTest
import MediaCopy.Effects.FileSystemTest qualified as FileSystemTest
import MediaCopy.FlowTest qualified as FlowTest
import MediaCopy.Interface.PaletteTest qualified as PaletteTest
import MediaCopy.Interface.Translation.CoverageTest qualified as CoverageTest
import MediaCopy.Interface.View.PlanSheetTest qualified as PlanSheetTest
import MediaCopy.Interface.WordingTest qualified as WordingTest
import MediaCopy.ModelTest qualified as ModelTest

main :: IO ()
main =
  defaultMain
    ( testGroup
        "mediacopy3000"
        [ DirectoryHashTest.tests
        , HashFormatTest.tests
        , JobTest.tests
        , PartTest.tests
        , FileSystemTest.tests
        , ModelTest.tests
        , PaletteTest.tests
        , CoverageTest.tests
        , PlanSheetTest.tests
        , WordingTest.tests
        , FlowTest.tests
        ]
    )
