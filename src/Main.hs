
--Essas linhas são pragmas de extensão de linguagem do Haskell. Elas habilitam recursos extras do compilador GHC, permitindo usar funcionalidades avançadas que não estão disponíveis no Haskell padrão.
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Web.Scotty
import qualified Data.Text.Lazy as TL
import qualified Data.Text as T
import System.Random (newStdGen, randomRs)
import Database.Persist
import Database.Persist.Sqlite
import Database.Persist.TH
import Data.Aeson (FromJSON, ToJSON, object, (.=))
import GHC.Generics (Generic)

-- Entidade: ShortUrl
share [mkPersist sqlSettings, mkMigrate "migrateAll"] [persistLowerCase|
ShortUrl
    code     T.Text
    original T.Text
    UniqueCode code
|]

-- JSON para POST
data ShortenRequest = ShortenRequest { url :: T.Text }
  deriving (Show, Generic)

instance FromJSON ShortenRequest
instance ToJSON ShortenRequest

main :: IO ()
main = do
    putStrLn "Rodando na porta 3000..."
    runSqlite "urls.db" $ runMigration migrateAll
    startApp

startApp :: IO ()
startApp = scotty 3000 $ do

    Web.Scotty.post "/shorten" $ do
        ShortenRequest original <- jsonData
        code <- liftIO generateCode
        liftIO $ runSqlite "urls.db" $
            insert_ $ ShortUrl code original
        json $ object ["shortened" .= ("http://localhost:3000/" <> code)]

    Web.Scotty.get "/:code" $ do
        code <- pathParam "code"
        result <- liftIO $ runSqlite "urls.db" $
            getBy $ UniqueCode code
        case result of
            Just (Entity _ (ShortUrl _ original)) -> redirect (TL.fromStrict original)
            Nothing -> text "URL não encontrada."

generateCode :: IO T.Text
generateCode = do
    gen <- newStdGen
    let chars = ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9']
        code = take 6 $ map (chars !!) $ randomRs (0, length chars - 1) gen
    return $ T.pack code
