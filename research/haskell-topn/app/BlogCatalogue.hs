{-# LANGUAGE OverloadedStrings #-}
module BlogCatalogue (Catalogue(..), collectLocales) where

import Control.Monad (foldM, unless, when)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, throwE)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Text.JSON as J
import WireJson (decodeWire)
import GitHubEvidence

data Catalogue = Catalogue
  { catalogueRepo :: Text, catalogueId :: Integer, directory :: Text, manifest :: Text, maxEntries :: Int }
  deriving (Eq,Show)

collectLocales :: Client -> Catalogue -> IO (Either Failure (M.Map Text Text))
collectLocales client cfg = runExceptT $ do
  except (required (catalogueId cfg > 0 && maxEntries cfg >= 2 && maxEntries cfg <= 1000 &&
    safe (directory cfg) && safe (manifest cfg)) "invalid Blog locale catalogue")
  first <- getRepo
  -- Bind the immutable revision to the default branch observed above.
  -- The client URL-encodes the branch name as a query parameter.
  commits <- ExceptT (arrayGet client (root <> "/commits") [("sha",T.unpack (defaultBranch first)),("per_page","1")])
  sha <- case commits of
    [row] -> except (get row "sha")
    _ -> throwE (SourceFailure "Blog HEAD observation incomplete")
  except (required (T.length sha == 40 && T.all (`elem` ("0123456789abcdef"::String)) sha) "invalid Blog revision")
  listing <- ExceptT (arrayGet client (root <> "/contents/" <> directory cfg) [("ref",T.unpack sha)])
  except (required (length listing < maxEntries cfg) "Blog locale listing capped")
  (seen,locales) <- foldM (resolve sha) (S.empty,M.empty) listing
  except (required (S.size seen < maxEntries cfg && M.size locales <= 2*maxEntries cfg) "Blog locale output exceeded")
  final <- getRepo
  unless (defaultBranch final == defaultBranch first) (throwE (VisibilityFailure "Blog branch changed"))
  pure locales
  where
    root = "/repos/" <> catalogueRepo cfg
    getRepo = do
      r <- ExceptT (repository client (catalogueRepo cfg) (Just (catalogueId cfg)))
      when (forked r || archived r) (throwE (VisibilityFailure "Blog locale source ineligible"))
      pure r
    resolve sha (seen,table) item = do
      kind <- except (get item "type")
      except (required (kind `elem` ["dir","file","symlink","submodule"]) "invalid Blog listing entry")
      if kind /= "dir" then pure (seen,table) else do
        name <- except (get item "name")
        except (required (safe name && name `S.notMember` seen) "invalid or duplicate Blog article directory")
        doc <- ExceptT (objectGet client (root <> "/contents/" <> directory cfg <> "/" <> name <> "/" <> manifest cfg)
          [("ref",T.unpack sha)])
        vars <- except (decodeManifest doc)
        result <- except (foldM add table vars)
        pure (S.insert name seen,result)
    get o key = maybe (Left (SourceFailure ("missing Blog field " <> key))) pure (value (M.lookup key o))
    safe s = not (T.null s) && T.length s <= 240 && s `notElem` [".",".."] &&
      T.all (\c -> c `elem` ("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._"::String)) s
    decodeManifest doc = do
      format <- get doc "encoding"
      required (format == "base64") "Blog manifest unavailable"
      content <- get doc "content"
      let encoded = T.filter (`notElem` (" \t\r\n" :: String)) content
      required (T.length encoded <= 349528) "Blog manifest exceeds size limit"
      raw <- either (const (Left (SourceFailure "invalid Blog manifest base64"))) pure
        (Base64.decode (T.encodeUtf8 encoded))
      let limit = 262144
      required (B.length raw <= limit) "Blog manifest exceeds size limit"
      txt <- either (const (Left (SourceFailure "Blog manifest not UTF-8"))) Right (T.decodeUtf8' raw)
      o <- case decodeWire (T.unpack txt) of
        J.Ok v -> asObject v
        J.Error _ -> Left (SourceFailure "invalid Blog manifest JSON")
      case M.lookup "variants" o of
        Just (J.JSArray xs) | length xs <= 32 -> traverse asObject xs
        _ -> Left (SourceFailure "Blog locale variants unavailable")
    add table row = do
      let whitespace c = c `elem` ("\t\n\v\f\r \x00a0\x1680\x2000\x2001\x2002\x2003\x2004\x2005\x2006\x2007\x2008\x2009\x200a\x2028\x2029\x202f\x205f\x3000\xfeff"::String)
      slug <- T.dropAround whitespace <$> get row "slug"
      locale <- T.dropAround whitespace <$> get row "locale"
      required (safe slug && not (T.null locale) && T.length locale <= 63 && M.notMember slug table &&
        M.size table < 2 * maxEntries cfg) "invalid or duplicate Blog locale"
      pure (M.insert slug locale table)
