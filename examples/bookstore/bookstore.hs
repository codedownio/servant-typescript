{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}
{-# LANGUAGE TypeOperators     #-}

module Main where

import           Data.Aeson               (FromJSON (..), defaultOptions)
import           Data.Aeson.Types         (FromJSON)
import           Data.Aeson.TypeScript.TH (deriveJSONAndTypeScript, deriveTypeScript)
import           Data.Data                (Proxy (..))
import           Data.Int                 (Int64)
import           Data.Text                (Text)
import           Servant.API
import           Servant.TypeScript       (ServantTypeScriptOptions (..),
                                           defaultServantTypeScriptOptions, writeTypeScriptLibrary')
import           Servant.TypeScript.Axios (axiosGetFunctions)
import           System.FilePath          ((</>))

---

type BookstoreAPI =
       "books"  :> ReqBody '[JSON] NewBook :> Post '[JSON] Book
  :<|> "books"  :> Capture "id" Int :> Get '[JSON] Book
  :<|> "books"  :> Capture "id" Int :> ReqBody '[JSON] NewBook :> Put '[JSON] Book
  :<|> "books"  :> Capture "id" Int :> DeleteNoContent
  :<|> "choose" :> ReqBody '[JSON] Choose :> PostNoContent

  :<|> "books"  :> QueryParam "author" Text
                :> QueryParam "startDate" Int
                :> QueryParam "endDate" Int
                :> QueryParam "limit" Int
                :> QueryParam "offset" Int
                :> Get '[JSON] [Book]

data Book = Book
  { bookId   :: Int
  , title    :: Text
  , author   :: String
  , quantity :: Int64
  } deriving (Eq, Show)

data NewBook = NewBook
  { nbTitle    :: Text
  , nbAuthor   :: Text
  , nbQuantity :: Int
  } deriving (Eq, Show)

data Choose
  = Ch1
  | Ch2
  deriving (Eq, Show)

bookstoreAPI :: Proxy BookstoreAPI
bookstoreAPI = Proxy

opts :: ServantTypeScriptOptions
opts =
  defaultServantTypeScriptOptions
    { getFunctions = axiosGetFunctions
    , typeDeclsFile = "client.types.d.ts"
    , generateTsConfig = True
    , generatePackageJson = True
    }

$(deriveJSONAndTypeScript defaultOptions ''Book)
$(deriveJSONAndTypeScript defaultOptions ''NewBook)
$(deriveJSONAndTypeScript defaultOptions ''Choose)
$(deriveTypeScript defaultOptions ''NoContent)

main :: IO ()
main = do
  writeTypeScriptLibrary' opts bookstoreAPI $ "examples" </> "bookstore" </> "api"
