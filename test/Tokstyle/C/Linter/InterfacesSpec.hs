{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.C.Linter.InterfacesSpec (spec) where

import           Data.Text             (Text)
import           Test.Hspec            (Spec, it)

import           Tokstyle.C.LinterSpec (shouldAccept, shouldWarn)


shouldWarn' :: [Text] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["interfaces"]


shouldAccept' :: [Text] -> IO ()
shouldAccept' = shouldAccept ["interfaces"]


-- | A table of functions that take an object first.
table :: [Text]
table =
    [ "typedef void rng_bytes_cb(void *self, unsigned char *bytes, int length);"
    , "typedef int rng_uniform_cb(void *self, int upper);"
    , "typedef struct Rng_Funcs {"
    , "  rng_bytes_cb *bytes;"
    , "  rng_uniform_cb *uniform;"
    , "} Rng_Funcs;"
    ]


spec :: Spec
spec = do
    it "accepts a table and its object in a struct of their own" $
        shouldAccept' $ table ++
            [ "typedef struct Rng { const Rng_Funcs *funcs; void *self; } Rng;"
            , "int rng_uniform(const Rng *rng, int upper) {"
            , "  return rng->funcs->uniform(rng->self, upper);"
            , "}"
            ]

    it "warns about a table and its object kept as fields of a bigger struct" $
        shouldWarn' (table ++
            [ "typedef struct Crypto { int count; const Rng_Funcs *rng_funcs; void *rng; } Crypto;"
            , "int crypto_uniform(const Crypto *c, int upper) {"
            , "  return c->rng_funcs->uniform(c->rng, upper);"
            , "}"
            ])
            [[ "error: `rng_funcs` and `rng` are a table of functions and the object it takes, kept as separate fields of `Crypto`: put them in a struct of their own [-Winterfaces]"
             , "   --> test.c:9:10"
             , "    |"
             , "   9|   return c->rng_funcs->uniform(c->rng, upper);"
             , "    |          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^"
             ]]

    it "warns about a table and its object passed separately" $
        shouldWarn' (table ++
            [ "int pick(const Rng_Funcs *funcs, void *obj, int upper) {"
            , "  return funcs->uniform(obj, upper);"
            , "}"
            ])
            [[ "error: `funcs` and `obj` are a table of functions and the object it takes, passed separately: pass them as one struct holding both [-Winterfaces]"
             , "   --> test.c:8:10"
             , "    |"
             , "   8|   return funcs->uniform(obj, upper);"
             , "    |          ^^^^^^^^^^^^^^^^^^^^^^^^^^"
             ]]

    it "warns about an object field named unlike the functions' object" $
        shouldWarn' (table ++
            [ "typedef struct Rng { const Rng_Funcs *funcs; void *user_data; } Rng;"
            , "int rng_uniform(const Rng *rng, int upper) {"
            , "  return rng->funcs->uniform(rng->user_data, upper);"
            , "}"
            ])
            [[ "error: `user_data` is the object of `Rng`'s functions, which call it `self`: give the field the same name [-Winterfaces]"
             , "   --> test.c:9:10"
             , "    |"
             , "   9|   return rng->funcs->uniform(rng->user_data, upper);"
             , "    |          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^"
             ]]

    it "accepts a table whose calls pass different objects" $
        shouldAccept' $ table ++
            [ "void sort(const Rng_Funcs *funcs, void *a, void *b) {"
            , "  funcs->bytes(a, 0, 0);"
            , "  funcs->bytes(b, 0, 0);"
            , "}"
            ]

    it "accepts a table of functions that don't take an object first" $
        shouldAccept'
            [ "typedef struct Tox Tox;"
            , "typedef void on_name_cb(Tox *tox, int friend_number);"
            , "typedef struct Dispatch { on_name_cb *on_name; } Dispatch;"
            , "void dispatch(const Dispatch *d, Tox *tox) {"
            , "  d->on_name(tox, 1);"
            , "}"
            ]

    it "leaves out functions that don't take the object" $
        shouldWarn'
            [ "typedef struct Loop Loop;"
            , "typedef int loop_run_cb(void *self, int timeout);"
            , "typedef void loop_kill_cb(Loop *loop);"
            , "typedef struct Loop_Funcs { loop_run_cb *run; loop_kill_cb *kill; } Loop_Funcs;"
            , "struct Loop { const Loop_Funcs *funcs; void *user_data; };"
            , "int loop_run(Loop *loop, int timeout) {"
            , "  return loop->funcs->run(loop->user_data, timeout);"
            , "}"
            , "void loop_kill(Loop *loop) {"
            , "  loop->funcs->kill(loop);"
            , "}"
            ]
            [[ "error: `user_data` is the object of `Loop`'s functions, which call it `self`: give the field the same name [-Winterfaces]"
             , "   --> test.c:7:10"
             , "    |"
             , "   7|   return loop->funcs->run(loop->user_data, timeout);"
             , "    |          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^"
             ]]
