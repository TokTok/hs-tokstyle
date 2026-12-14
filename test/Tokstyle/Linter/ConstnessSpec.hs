{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.Linter.ConstnessSpec (spec) where

import           Data.Text           (Text)
import           Test.Hspec          (Spec, it)

import           Tokstyle.LinterSpec (shouldAccept, shouldAcceptLocal,
                                      shouldWarnLocal)


shouldWarn' :: [Text] -> [[Text]] -> IO ()
shouldWarn' = shouldWarnLocal ["constness"]


shouldAccept' :: [Text] -> IO ()
shouldAccept' = shouldAcceptLocal ["constness"]


spec :: Spec
spec = do
    it "should not give diagnostics on parameters or pointer or array types" $ do
        shouldAccept'
            [ "int a(int b) {"
            , "  int *a = get();"
            , "  int b[3];"
            , "  return *a + b[0];"
            , "}"
            ]

    it "should not give diagnostics on locals of an array typedef from another file" $ do
        shouldAccept ["constness"]
            [ ("test.h", [ "typedef uint8_t Key[32];" ])
            , ("test.c",
                [ "void fill(uint8_t *key);"
                , "int a(void) {"
                , "  Key key;"
                , "  fill(key);"
                , "  return key[0];"
                , "}"
                ])
            ]

    it "should give diagnostics on locals that can be const" $ do
        shouldWarn'
            [ "int a(int b) {"
            , "  int a = get();"
            , "  return a;"
            , "}"
            ]
            [[ "warning: variable `a` is never written to and can be declared `const` [-Wconstness]"
             , "   --> test.c:2:7"
             , "    |"
             , "   2|   int a = get();"
             , "    |       ^"
             ]]
