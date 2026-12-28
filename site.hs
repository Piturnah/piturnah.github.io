{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (filterM)
import Crypto.Hash (Digest, SHA1, hashlazy)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (isNothing)
import qualified Data.Text as T
import Hakyll
import Hakyll.Core.Compiler.Internal (compilerNoResult)
import qualified Skylighting as S
import System.FilePath
import Text.Blaze.Html.Renderer.String (renderHtml)
import Text.Pandoc.Options

emptyField :: String -> Context a
emptyField name = boolField name $ const True

stringField :: String -> (Item a -> String) -> Context a
stringField name f = field name $ pure . f

emptyItem :: Identifier -> Item String
emptyItem = flip Item ""

-- The default context, plus the highlighted source of this file for the
-- backdrop, its line count to pace the scroll on the home page, and
-- $hash("path")$ to bust browser caches of a file when it changes.
siteContext :: Context String
siteContext =
    defaultContext
        <> field "siteSource" (const siteSource)
        <> field "siteSourceLines" (const $ show . length . filter (== '\n') <$> siteSource)
        <> functionField "hash" hashFile
  where
    siteSource = loadSnapshotBody "site.hs" "source"
    hashFile [path] _ = contentHash <$> loadBody (fromFilePath path)
    hashFile _ _ = fail "hash takes one path"

-- The first 8 hex digits of the SHA-1 of a file's contents.
contentHash :: BL.ByteString -> String
contentHash = take 8 . show . (hashlazy :: BL.ByteString -> Digest SHA1)

-- Render Haskell source as syntax-highlighted HTML, in blocks of 40 lines.
-- Firefox only animates small elements smoothly, so the scrolling backdrop on
-- the home page moves each block on its own.
highlightHaskell :: Item String -> Compiler (Item String)
highlightHaskell = traverse $ \src -> do
    syntax <-
        maybe (fail "no Haskell syntax") pure $
            S.lookupSyntax "haskell" S.defaultSyntaxMap
    either fail (pure . concatMap render . chunksOf 40) $
        S.tokenize (S.TokenizerConfig S.defaultSyntaxMap False) syntax $
            T.stripEnd (T.pack src)
  where
    -- End each block with exactly one newline, so that inline they read as
    -- one file and the line count matches the layout.
    render = renderHtml . S.formatHtmlInline opts . (++ [[]])
    -- Stop highlight.js on blog pages from re-highlighting it.
    opts = S.defaultFormatOpts{S.codeClasses = ["nohighlight"]}
    chunksOf n = takeWhile (not . null) . map (take n) . iterate (drop n)

mdRoute :: Routes
mdRoute = customRoute $ (</> "index.html") . dropExtension . toFilePath

compileWith :: Compiler (Item String) -> Rules ()
compileWith compiler = compile $ do
    identifier <- getUnderlying
    layout <- getMetadataField identifier "layout"
    compiler >>= case layout of
        Just "none" -> pure
        Just path -> loadAndApplyTemplate (fromFilePath path) siteContext
        Nothing -> loadAndApplyTemplate "_templates/default.html" siteContext

filterUnlisted :: (MonadMetadata m) => [Item String] -> m [Item String]
filterUnlisted = filterM $ \item ->
    isNothing <$> getMetadataField (itemIdentifier item) "unlisted"

loadPosts :: Compiler ([Item String], Context String)
loadPosts = do
    posts <-
        recentFirst
            =<< filterUnlisted
            =<< loadAll ("blog/*" .&&. complement "blog/index.html")
    let lastPost = last posts
    let postCtx =
            mapContextBy (== "url") dropFileName defaultContext
                <> stringField
                    "bullet"
                    ( \item ->
                        if itemBody item == itemBody lastPost
                            then "&#x2514;&#x2500;"
                            else "&#x251c;&#x2500;"
                    )
    pure (posts, postCtx)

getContext :: Item a -> Context a
getContext item = Context $ \k _ _ -> do
    value <- getMetadataField (itemIdentifier item) k
    maybe (compilerNoResult []) (return . StringField) value

main :: IO ()
main = hakyll $ do
    match "_templates/*" . compile $ templateCompiler

    create ["index.html"] $ do
        route idRoute
        compile $ do
            (posts, postCtx) <- loadPosts
            let ctx = siteContext <> listField "posts" postCtx (pure posts)
            loadAndApplyTemplate "_templates/index.html" ctx $
                emptyItem "index.html"

    create ["music/index.html"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< filterUnlisted =<< loadAllSnapshots "music/sotw/*" "content"
            let lastPost = head posts
            let ctx =
                    constField "layout" "none"
                        <> getContext lastPost
                        <> listField
                            "posts"
                            ( mapContextBy
                                (== "url")
                                dropFileName
                                defaultContext
                            )
                            (pure . drop 1 $ posts)
                        <> siteContext
            loadAndApplyTemplate "_templates/music.html" ctx $
                lastPost
                    { itemIdentifier = "music/index.html"
                    , itemBody = itemBody lastPost
                    }

    match "blog/**.md" $ do
        route mdRoute
        compile $
            pandocCompilerWith
                defaultHakyllReaderOptions
                defaultHakyllWriterOptions{writerMathMethod = MathJax ""}
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate
                    "_templates/default.html"
                    (siteContext <> emptyField "blog")

    create ["atom.xml"] $ do
        route idRoute
        compile $
            loadAll ("blog/*" .&&. complement "blog/index.html")
                >>= filterUnlisted
                >>= recentFirst
                >>= renderAtom
                    FeedConfiguration
                        { feedTitle = "piturnah.xyz"
                        , feedDescription = "Pit's blog"
                        , feedAuthorName = "Peter Hebden"
                        , feedAuthorEmail = ""
                        , feedRoot = "https://piturnah.xyz"
                        }
                    defaultContext

    create ["music/atom.xml"] $ do
        route idRoute
        compile $
            loadAll "music/sotw/*"
                >>= recentFirst
                >>= renderAtom
                    FeedConfiguration
                        { feedTitle = "Pit's Song of the Week"
                        , feedDescription =
                            "Weekly(ish) ramblings on my favourite music"
                        , feedAuthorName = "Peter Hebden"
                        , feedAuthorEmail = ""
                        , feedRoot = "https://piturnah.xyz"
                        }
                    ( field "title" getTitle
                        <> field "description" getDescription
                        <> mapContextBy (== "url") dropFileName defaultContext
                    )

    create ["blog/index.html"] $ do
        route idRoute
        compile $ do
            (posts, postCtx) <- loadPosts
            loadAndApplyTemplate
                "_templates/blog.html"
                (listField "posts" postCtx $ pure posts)
                (emptyItem "blog/index.html")
                >>= loadAndApplyTemplate
                    "_templates/default.html"
                    siteContext

    match "site.hs" $ do
        route (constRoute "site.hs/index.html")
        compile $ do
            source <- getResourceBody
            _ <- highlightHaskell source >>= saveSnapshot "source"
            applyTemplate "<pre>$body$</pre>" defaultContext $ escapeHtml <$> source

    -- Compile the SOTWs.
    match "music/sotw/**.md" $ do
        route mdRoute
        compile $
            pandocCompiler
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate
                    "_templates/sotw_archive_post.html"
                    siteContext

    match "palette/index.html" . version "colours" $ do
        route $ constRoute "colours/index.html"
        compileWith getResourceBody

    -- Stylesheets and scripts are loaded as bytes so that pages can hash them.
    match ("css/*.css" .||. "assets/**.js") $ route idRoute >> compile getResourceLBS
    match "**.md" $ route mdRoute >> compileWith pandocCompiler
    match "**.html" $ route idRoute >> compileWith getResourceBody
    match "**" $ route idRoute >> compile copyFileCompiler
  where
    getDescription :: Item a -> Compiler String
    getDescription item = do
        published <- getMetadataField (itemIdentifier item) "published"
        pure $ case published of
            Nothing -> "My song of the week"
            Just date -> "My song of the week for " ++ date

    getTitle :: Item a -> Compiler String
    getTitle item = do
        song <- getMetadataField (itemIdentifier item) "song"
        artist <- getMetadataField (itemIdentifier item) "artist"
        pure . concat $
            [ maybe "[missing title]" escapeHtml song
            , " by "
            , maybe "[missing artist]" escapeHtml artist
            ]
