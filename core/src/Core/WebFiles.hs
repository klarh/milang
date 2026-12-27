{-# LANGUAGE TemplateHaskell #-}
-- | The JS and HTML the web target (--target web) builds programs with,
-- from core/web. (The Makefile touches this module when one of them
-- changes: cabal would not rebuild it otherwise.)
module Core.WebFiles (webNodePre, webModulePost, webPage, webLibrary) where

import Data.FileEmbed (embedFile)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

webNodePre, webModulePost, webPage, webLibrary :: String
webNodePre = T.unpack (TE.decodeUtf8 $(embedFile "web/node-pre.js"))
webModulePost = T.unpack (TE.decodeUtf8 $(embedFile "web/module-post.js"))
webPage = T.unpack (TE.decodeUtf8 $(embedFile "web/page.html"))
webLibrary = T.unpack (TE.decodeUtf8 $(embedFile "web/library.js"))
