module Servant.TypeScript.Axios
  ( axiosGetFunctions
  ) where

import           Control.Lens
import           Data.Aeson.TypeScript.TH (TSType)
import           Data.Data                (Proxy (..))
import           Data.List                (nub)
import           Data.Maybe
import           Data.String.Interpolate
import           Data.Text                (Text)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as E
import           GHC.OldList              (sort)
import           Servant.Foreign.Internal as FI
import           Servant.TypeScript       (LangTS,
                                           ServantTypeScriptOptions (extraTypes, getFunctions),
                                           defaultServantTypeScriptOptions)
import           System.FilePath          ((</>))

---

type GetFunctionsFn = (Req Text -> Text) -> [Req Text] -> Text

axiosGetFunctions :: GetFunctionsFn
axiosGetFunctions getFunctionName reqs =
  header reqs
    <> T.intercalate "\n" (fmap (reqToFunction getFunctionName) reqs)

header :: [Req Text] -> Text
header reqs =
  T.unlines
    [ "import axios, { type AxiosPromise } from 'axios';"
    , "import queryString from 'query-string';"
    , ""
    , "export let BASE_URL = 'http://127.0.0.1:8080';"
    , ""
    , "export function setBaseUrl(url: string): void {"
    , "  BASE_URL = url;"
    , "}"
    , ""
    , "const axios_ = axios.create({ baseURL: BASE_URL });"
    ]

reqToFunction :: (Req Text -> Text) -> Req Text -> Text
reqToFunction getFunctionName req =
    [i|
export function #{getFunctionName req}(#{getFunctionArgs req}): AxiosPromise<#{getReturnType req}> {
  return axios_({
    url: `#{getPath req}`#{if hasParamArg req then " + '?' + queryString.stringify(params)" else ("" :: Text)},
    method: "#{req ^. reqMethod}",
    responseType: "json",
#{case (req ^. reqBody) of
    Nothing -> ("" :: Text)
    Just _  -> "    data: body," }
  });
}|]

getFunctionArgs :: Req Text -> Text
getFunctionArgs req =
  [bodyArg] <> captureArgs <> [paramArg]
    & catMaybes
    & T.intercalate ", "
  where
    bodyArg = case req ^. reqBody of
        Nothing -> Nothing
        Just x  -> Just [i|body: #{x}|]

    captureArgs = fmap formatCaptureArg (req ^. (reqUrl . path))
    paramArg = getParamArg req

getParamArg :: Req Text -> Maybe Text
getParamArg req
  | params_ == [] = Nothing
  | otherwise = Just $ "params: { " <> T.intercalate ", " params_ <> " }"
  where
    params_ = formatQueryArg <$> (req ^. (reqUrl . queryStr))

hasParamArg :: Req Text -> Bool
hasParamArg req = isJust (getParamArg req)

formatCaptureArg :: Segment Text -> Maybe Text
formatCaptureArg (Segment (Static {})) = Nothing
formatCaptureArg (Segment (Cap arg)) = Just [i|#{arg ^. (argName . _PathSegment)}: #{arg ^. argType}|]

formatQueryArg :: QueryArg Text -> Text
formatQueryArg arg = case arg ^. queryArgType of
  Normal  -> [i|#{name}?: #{typ}|]
  Flag    -> [i|#{name}?: boolean|]
  FI.List -> [i|#{name}?: [#{typ}]|]
  where
    qaName = arg ^. queryArgName
    name = qaName ^. (argName . _PathSegment)
    typ = qaName ^. argType

getReturnType :: Req Text -> Text
getReturnType req = fromMaybe "void" (req ^. reqReturnType)

getPath :: Req Text -> Text
getPath req = "/" <> T.intercalate "/" (fmap formatPathSegment (req ^. (reqUrl . path)))
  where
    formatPathSegment :: Segment Text -> Text
    formatPathSegment (Segment (Static (PathSegment t)))                = t
    formatPathSegment (Segment (Cap ((^. argName) -> (PathSegment t)))) = [i|${#{t}}|]

showT :: (Show a) => a -> Text
showT = T.pack . show
