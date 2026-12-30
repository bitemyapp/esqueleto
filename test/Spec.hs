module Main where

import Test.Hspec
import Test.Hspec.Core.Spec

import Common.Record (testRecordDecoding)
import Common.Test.Select (testProcessRow)
import qualified MySQL.Test as MySQL
import qualified PostgreSQL.Test as Postgres
import qualified SQLite.Test as SQLite

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
    parallel $ describe "Esqueleto" $ do
        testProcessRow
        testRecordDecoding
        describe "SQLite" $ do
            sequential $ SQLite.spec
        describe "MySQL" $ do
            sequential $ MySQL.spec
        describe "Postgresql" $ do
            sequential $ Postgres.spec
