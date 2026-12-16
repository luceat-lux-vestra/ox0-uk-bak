{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Publications
import System.Exit (die)

main :: IO ()
main = do
  let now = read "2026-12-16 08:21:00 UTC" :: UTCTime
      originBy name = case filter ((== name) . label) origins of
        [o] -> o
        _ -> error "bad test source"
      k = originBy "Knowledge"
      b = originBy "Writing"
      u = "https://ek.ox0.uk/concepts/article"
      bu = "https://blog.ox0.uk/a-verified-en/"
      html lang url meta =
        "<!DOCTYPE html><html lang='" <> lang <> "'><head><title>Article</title><link rel='canonical' href='" <>
        url <> "'>" <> meta <> "</head><body><h1>Article</h1></body></html>"
      row url date = "<item><title><![CDATA[Evidence & bounds]]></title><link>" <> url <>
        "</link><pubDate>" <> date <> "</pubDate></item>"
      rss rows = "<?xml version='1.0'?><rss version='2.0'><channel>" <> rows <> "</channel></rss>"
      valid = "Mon, 14 Dec 2026 08:30:51 GMT"
      one raw = do
        xs <- parseFeed raw
        case xs of
          [x] -> Right x
          _ -> Left "test input did not yield one item"
      estimate o url date page = one (rss (row url date)) >>= \x -> admit now o x page
      check name result = unless result (die ("FAIL " <> name))
  liveKnowledge <- either die pure (estimate k u valid (html "ko" u "<meta property='og:title' content='Proof &amp; bounds · EK'>"))
  check "decoded editorial title" (headline liveKnowledge == "Proof & bounds")
  check "Quartz timestamp is not publication evidence" (publishedAt liveKnowledge == Nothing)
  liveWriting <- either die pure (estimate b bu valid (html "en" bu ""))
  check "Ghost timestamp is parsed" (publishedAt liveWriting == Just (read "2026-12-14 08:30:51 UTC"))
  let knownBad :: [(String, Either String Update)]
      knownBad =
        [ ("foreign target", estimate k "https://unrelated.invalid/x" valid (html "ko" u ""))
        , ("dot segment", estimate k "https://ek.ox0.uk/x/../y" valid (html "en" u ""))
        , ("canonical mismatch", estimate k u valid (html "ko" (u <> "changed") ""))
        , ("inert canonical", estimate k u valid (html "ko" u "<template><meta property='og:title' content='fake'></template>"))
        , ("duplicate canonical", estimate k u valid (html "ko" u ("<link rel='canonical' href='" <> u <> "'>")))
        , ("duplicate language attributes", estimate k u valid (T.replace "lang='ko'" "lang='ko' lang='en'" (html "ko" u "")))
        , ("Korean editorial text", estimate k u valid (html "ko" u "<meta property='og:title' content='한국어와 Haskell'>"))
        , ("internal host in editorial text", estimate k u valid (html "ko" u "<meta property='og:title' content='See npm.ox0.uk'>"))
        , ("wrong writing locale", estimate b bu valid (html "ko" bu ""))
        , ("wrong writing path", estimate b "https://blog.ox0.uk/a-verified/" valid (html "en" bu ""))
        , ("future writing date", estimate b bu "Thu, 17 Dec 2026 08:30:51 GMT" (html "en" bu ""))
        , ("invalid date", estimate b bu "later" (html "en" bu ""))
        ]
  forM_ knownBad $ \(name, actual) -> check name (isLeft actual)
  check "DTD rejected" (isLeft (parseFeed ("<!DOCTYPE rss>" <> rss (row u valid))))
  check "multiple channels rejected" (isLeft (parseFeed "<rss><channel/><channel/></rss>"))
  check "oversized feed rejected" (isLeft (parseFeed (rss (T.concat (replicate 101 (row u valid))))))
  putStrLn "PASS: 18 publication contract checks"
