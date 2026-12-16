{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Publications
import Representation (Media(..),EvidenceFailure(..),validateHeaders)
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
  check "ordinary styles and titles remain admissible"
    (not (isLeft (estimate k u valid (html "ko" u "<style>.x::before{content:'<em>example</em>'}</style>"))))
  check "ordinary scripts with quoted attributes remain admissible"
    (not (isLeft (estimate k u valid (html "ko" u "<script data-label='size > 2'>const count = 3;</script>"))))
  check "foreign script processing is outside the supported metadata subset"
    (isLeft (estimate k u valid (T.replace "</body>" "<svg><script>data</script></svg></body>" (html "ko" u ""))))
  check "ambiguous scripting fallback is outside the supported metadata subset"
    (isLeft (estimate k u valid (T.replace "</body>" "<noscript>Alternative text</noscript></body>" (html "ko" u ""))))
  check "Quartz timestamp is not publication evidence" (publishedAt liveKnowledge == Nothing)
  let encoded = "https://ek.ox0.uk/concepts/%EA%B0%80"
  check "percent-encoded public path carries a verified English title" (case estimate k encoded valid (html "ko" encoded "") of Right x -> articleUrl x == encoded; _ -> False)
  liveWriting <- either die pure (estimate b bu valid (html "en" bu ""))
  check "Ghost timestamp is parsed" (publishedAt liveWriting == Just (read "2026-12-14 08:30:51 UTC"))
  let knownBad :: [(String, Either String Update)]
      knownBad =
        [ ("foreign target", let path = "https://unrelated.invalid/x" in estimate k path valid (html "ko" path ""))
        , ("dot segment", let path = "https://ek.ox0.uk/x/../y" in estimate k path valid (html "en" path ""))
        , ("encoded dot segments", let path = "https://ek.ox0.uk/x/%2e%2e/y" in estimate k path valid (html "en" path ""))
        , ("double-encoded path", estimate k "https://ek.ox0.uk/x/%252e" valid (html "en" u ""))
        , ("canonical mismatch", estimate k u valid (html "ko" (u <> "changed") ""))
        , ("inert canonical", estimate k u valid (html "ko" u "<template><meta property='og:title' content='fake'></template>"))
        , ("body element ends the metadata head", estimate k u valid (html "ko" u "<div>Article summary</div><meta property='og:title' content='After body'>"))
        , ("duplicate canonical", estimate k u valid (html "ko" u ("<link rel='canonical' href='" <> u <> "'>")))
        , ("duplicate language attributes", estimate k u valid (T.replace "lang='ko'" "lang='ko' lang='en'" (html "ko" u "")))
        , ("Korean editorial text", estimate k u valid (html "ko" u "<meta property='og:title' content='한국어와 Haskell'>"))
        , ("internal host in editorial text", estimate k u valid (html "ko" u "<meta property='og:title' content='See npm.ox0.uk'>"))
        , ("wrong writing locale", estimate b bu valid (html "ko" bu ""))
        , ("wrong writing path", let path = "https://blog.ox0.uk/a-verified/" in estimate b path valid (html "en" path ""))
        , ("future writing date", estimate b bu "Thu, 17 Dec 2026 08:30:51 GMT" (html "en" bu ""))
        , ("invalid date", estimate b bu "later" (html "en" bu ""))
        ]
  forM_ knownBad $ \(name, actual) -> check name (isLeft actual)
  check "DTD rejected" (isLeft (parseFeed ("<!DOCTYPE rss>" <> rss (row u valid))))
  check "multiple channels rejected" (isLeft (parseFeed "<rss><channel/><channel/></rss>"))
  check "oversized feed rejected" (isLeft (parseFeed (rss (T.concat (replicate 101 (row u valid))))))
  let heads extra = "HTTP/2 200\r\n" <> extra <> "\r\n"
      checkHttp text result = check text result
  checkHttp "UTF-8 response with quoted parameter" (validateHeaders Article (heads "Content-Type: text/html; charset=\"utf-8\"; foo=\"a;b\"\r\n") == Right ())
  checkHttp "HTTP trailers do not replace the response status"
    (validateHeaders Article (heads "Content-Type: text/html\r\nTransfer-Encoding: chunked\r\n" <>
      "X-Elapsed: 2\r\n\r\n") == Right ())
  checkHttp "the final status, not an earlier 200, controls admission"
    (isLeft (validateHeaders Article (heads "Content-Type: text/html\r\n" <> "HTTP/2 503\r\n\r\n")))
  checkHttp "charset ambiguity rejected" (isLeft (validateHeaders Article (heads "Content-Type: text/html; charset=utf-8; charset=utf-8\r\n")))
  checkHttp "partial response rejected even with empty content-range" (isLeft (validateHeaders Feed (heads "Content-Range:\r\n")))
  checkHttp "conflicting HTTP framing rejected" (isLeft (validateHeaders Feed (heads "Content-Length: 11\r\nTransfer-Encoding: chunked\r\n")))
  checkHttp "non-document does not masquerade as HTML" (case validateHeaders Article (heads "Content-Type: image/png\r\n") of Left (NotArticle _) -> True; _ -> False)
  checkHttp "HTML attachment disqualified" (case validateHeaders Article (heads "Content-Type: text/html\r\nContent-Disposition: attachment; filename=\"x.html\"\r\n") of Left (NotArticle _) -> True; _ -> False)
  checkHttp "explicit non-UTF response rejected" (isLeft (validateHeaders Feed (heads "Content-Type: application/rss+xml; charset=windows-1252\r\n")))
  checkHttp "unclear compression disqualified" (isLeft (validateHeaders Feed (heads "Content-Encoding:\r\n")))
  checkHttp "case-insensitive HTTP Refresh is not valid article evidence"
    (isLeft (validateHeaders Article (heads "Content-Type: text/html\r\nReFrEsH: 0;url=https://example.invalid/\r\n")))
  let [knowledge,research,writingSource] = origins
      exactPageDate = read "2026-12-10 00:00:00 UTC" :: UTCTime
      otherPageDate = read "2026-12-11 00:00:00 UTC" :: UTCTime
      fixtureNow = read "2026-12-16 00:00:00 UTC" :: UTCTime
      feedDate = "Sat, 12 Dec 2026 00:00:00 GMT"
      make undatedUrl date = Update knowledge "Title" undatedUrl date "en"
  check "Writing uses the RSS date even when the HTML date disagrees"
    (publicationDate fixtureNow writingSource feedDate [exactPageDate] ==
      Just (Just (read "2026-12-12 00:00:00 UTC")))
  check "Writing must not use a page date as a substitute for absent RSS date"
    (publicationDate fixtureNow writingSource "" [exactPageDate] == Nothing)
  check "Quartz rebuild dates must not be treated as publication dates"
    (publicationDate fixtureNow knowledge feedDate [] == Just Nothing)
  check "Quartz page date is authoritative and conflicting page dates fail closed"
    (publicationDate fixtureNow knowledge feedDate [exactPageDate] == Just (Just exactPageDate) &&
      publicationDate fixtureNow knowledge feedDate [exactPageDate,otherPageDate] == Nothing)
  check "Undated Quartz candidates preserve feed order rather than sorting by URL"
    (map articleUrl (rankPublications [make "z" Nothing,make "a" Nothing,make "m" (Just exactPageDate)]) ==
      ["m","z","a"])
  check "Undated candidates prefer origin label while preserving within-origin feed order"
    (map articleUrl (rankPublications
      [(make "research-first" Nothing){origin=research}, make "knowledge-first" Nothing,
       (make "research-second" Nothing){origin=research}, make "knowledge-second" Nothing]) ==
      ["knowledge-first","knowledge-second","research-first","research-second"])
  putStrLn "PASS: publication admission, date authority, feed ordering and HTTP representation checks"
