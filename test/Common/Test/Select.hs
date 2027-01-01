{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Common.Test.Select where

import Common.Test.Import
import Control.Monad.Trans.State.Strict (runStateT)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Proxy (Proxy(..))
import Database.Esqueleto.Internal.Internal (SqlSelect(..))
import System.Mem (getAllocationCounter)

-- An existing instance that only implements whole-row decoding.
newtype TwoColumns = TwoColumns [PersistValue]
    deriving (Eq, Show)

instance SqlSelect TwoColumns TwoColumns where
    sqlSelectCols _ _ = mempty
    sqlSelectColCount _ = 2
    sqlSelectProcessRow = Right . TwoColumns

type PersonPrefix = Either Text (Maybe (Entity Person), [PersistValue])

-- Force the complete result, including the suffix, for both decoders.
{-# NOINLINE prefixAllocation #-}
prefixAllocation :: PersonPrefix -> [PersistValue] -> ([PersistValue] -> PersonPrefix) -> IO Int64
prefixAllocation expected row decode = do
    countBefore <- getAllocationCounter
    let result = decode row
    _ <- evaluate (result == expected)
    countAfter <- getAllocationCounter
    result `shouldBe` expected
    pure (countBefore - countAfter)

checkPrefixAllocation :: [PersistValue] -> Maybe (Entity Person) -> Expectation
checkPrefixAllocation columns expected = do
    let width = sqlSelectColCount (Proxy @(SqlExpr (Maybe (Entity Person))))
        sentinel = [PersistInt64 7]
        measure = prefixAllocation (Right (expected, sentinel)) (columns ++ sentinel)
        copy xs = case splitAt width xs of
            (cols, rest) -> do
                person <- sqlSelectProcessRow cols
                pure (person, rest)
        decode = runStateT sqlSelectProcessRowPrefix
    _ <- measure copy
    _ <- measure decode
    copied <- measure copy
    actual <- measure decode
    actual `shouldSatisfy` (< copied)

testProcessRow :: Spec
testProcessRow = describe "sqlSelectProcessRow" $ do
    it "bounds a custom decoder inside a nested projection" $ do
        let cell = Value . PersistInt64
            two = TwoColumns [PersistInt64 2, PersistInt64 3]
        sqlSelectProcessRow (map PersistInt64 [1..6]) `shouldBe`
            Right ((cell 1 :& two, cell 4, cell 5) :& cell 6)

    it "passes every remaining column to the final value" $ do
        let cell = Value . PersistInt64
            key = Value (PersistList [PersistInt64 3, PersistInt64 4])
        sqlSelectProcessRow (map PersistInt64 [1..4]) `shouldBe`
            Right (cell 1 :& (cell 2, key))

    it "leaves short rows to the individual decoders" $ do
        let empty = Value (PersistList [])
        sqlSelectProcessRow [PersistInt64 1] `shouldBe`
            Right (Value (PersistInt64 1) :& empty :& empty)

    let person = Entity (toSqlKey 42) (Person "Ada" Nothing Nothing 7)
        present = [PersistInt64 42, toPersistValue ("Ada" :: String),
                   PersistNull, PersistNull, PersistInt64 7]
        missing = replicate 5 PersistNull

    it "bounds missing and present entities between adjacent null columns" $ do
        let nullValue = Value PersistNull
        sqlSelectProcessRow (missing ++ [PersistNull] ++ present ++ [PersistNull])
            `shouldBe` Right (Nothing :: Maybe (Entity Person), nullValue,
                              Just person, nullValue)

    it "allocates less for a missing entity than copying its columns" $
        checkPrefixAllocation missing Nothing

    it "allocates less for a present entity than copying its columns" $
        checkPrefixAllocation present (Just person)

    it "rejects a partially null entity without borrowing the next column" $ do
        let row = [PersistInt64 1, PersistNull, PersistNull, PersistNull,
                   PersistInt64 7, PersistInt64 8]
            result = sqlSelectProcessRow row
                :: Either Text (Maybe (Entity Person), Value Int)
        result `shouldSatisfy` isLeft

    it "stops at the first decoding error" $ do
        let row = [PersistNull, error "decoded after failure", PersistInt64 1]
            result = sqlSelectProcessRow row
                :: Either Text (Value Int :& Value Int :& Value Int)
        result `shouldSatisfy` isLeft

testSelect :: SpecDb
testSelect = do
    describe "select" $ do
        itDb "works for a single value" $ do
            ret <- select $ return $ val (3 :: Int)
            asserting $ ret `shouldBe` [ Value 3 ]

        itDb "works for a pair of a single value and ()" $ do
            ret <- select $ return (val (3 :: Int), ())
            asserting $ ret `shouldBe` [ (Value 3, ()) ]

        itDb "works for a single ()" $ do
            ret <- select $ return ()
            asserting $ ret `shouldBe` [ () ]

        itDb "works for a single NULL value" $ do
            ret <- select $ return nothing
            asserting $ ret `shouldBe` [ Value (Nothing :: Maybe Int) ]

        itDb "keeps a missing entity separate from adjacent columns" $ do
            let author = Person "Alice" (Just 30) Nothing 7
            key <- insert author
            ret <- select $ do
                person :& post <- from $
                    table @Person
                    `leftJoin` table @BlogPost
                    `on` (\(p :& b) ->
                        just (p ^. PersonId) ==. b ?. BlogPostAuthorId)
                where_ (person ^. PersonId ==. val key)
                pure $ person :& (post, person ^. PersonAge, ())
                    :& person ^. PersonFavNum
            asserting $ ret `shouldBe`
                [Entity key author :& (Nothing, Value (Just 30), ()) :& Value 7]
