{-# LANGUAGE OverloadedStrings #-}

import           Crypto.Hash (Digest, MD5, hashlazy)
import           Control.Applicative
import           Data.Functor ((<$>))
import           Data.Binary (encode)
import           Control.Monad (forM)
import           Data.List (isSuffixOf, intercalate)
import           Data.Monoid (mappend)
import qualified Data.Set as S
import           Data.Time.Clock (nominalDiffTimeToSeconds)
import           Data.Time.Format (TimeLocale (..), defaultTimeLocale)
import           Data.Time.Clock.POSIX (getPOSIXTime)
import           GHC.IO.Encoding (utf8, setLocaleEncoding, setFileSystemEncoding, setForeignEncoding)
import Hakyll
import           Text.Pandoc.Options
import           Text.Pandoc.Templates
import           Text.Pandoc.SideNote (usingSideNotes)
import           Text.Pandoc.Extensions (enableExtension)
import           Text.Pandoc.Definition (Pandoc, Block (..), Inline (..))
import           Text.Pandoc.Walk (walk, walkM)
import qualified Data.Text as T
import           System.Exit (ExitCode (..))
import           System.Process (readProcessWithExitCode)
import           Text.Regex (subRegex, mkRegex)
--------------------------------------------------------------------------------
main :: IO ()
main = do
    setLocaleEncoding utf8
    setFileSystemEncoding utf8
    setForeignEncoding utf8
    runHakyll

runHakyll :: IO ()
runHakyll = hakyll $ do
    epoch <- preprocess $ nominalDiffTimeToSeconds <$> getPOSIXTime

    let timeHash = take 6 $ show (hashlazy (encode epoch) :: Digest MD5)
    let defaultCtxWithTimeHash =
            constField "timehash" timeHash <>
            defaultContext
    let siteCtx =
          deIndexedUrlField "url" `mappend`
          constField "root" (siteRoot siteConf) `mappend`
          constField "gaId" (siteGaId siteConf) `mappend`
          constField "feedUrl" "/atom.xml" `mappend`
          metaDescriptionField `mappend`
          defaultCtxWithTimeHash
    let postCtx =
            deIndexedUrlField "url" `mappend`
            dateFieldWith ruTimeLocale "date" "%-d %B %Y" `mappend`
            dateField "datetime" "%Y-%m-%d" `mappend`
            siteCtx
    let tagsCtx tags =
            tagLinksField "prettytags" tags `mappend`
            postCtx
    let homeCtx tags list =
            constField "posts" list `mappend`
            constField "title" "Начало начал" `mappend`
            field "taglist" (\_ -> renderTagCloud' tags) `mappend`
            siteCtx
    let allPostsCtx =
            constField "title" "Все заметки" `mappend`
            postCtx
    let postList tags pattern preprocess' = do
            postItemTpl <- loadBody "templates/postitem.html"
            posts <- loadAll pattern
            processed <- preprocess' posts
            applyTemplateList postItemTpl (tagsCtx tags) processed

    -- Build tags
    tags <- buildTags "posts/*" (fromCapture "tags/*.html")

    match "js/*" $ do
        route   idRoute
        compile copyFileCompiler

    match "images/*" $ do
        route   idRoute
        compile copyFileCompiler

    match "css/**.scss" $ do
        route   $ setExtension ".min.css"
        compile $ getResourceString >>=
            withItemBody (unixFilter "sass" ["--stdin", "--style=compressed"])

    match "posts/*" $ do
        route wordpressRoute
        compile $ do
            underlying <- getUnderlying
            toc <- getMetadataField underlying "toc"
            pandocCustomCompiler (maybe False (\bool -> bool == "true") toc)
                >>= applyFilter youtubeFilter
                >>= loadAndApplyTemplate "templates/post.html"        (tagsCtx tags)
                >>= loadAndApplyTemplate "templates/disqus.html"      (tagsCtx tags)
                >>= loadAndApplyTemplate "templates/default.html"     (tagsCtx tags)
                >>= relativizeUrls
                >>= deIndexUrls

    -- Render posts list
    create ["posts.html"] $ do
        route idRoute
        compile $ do
            posts <- loadAll "posts/*"
            sorted <- recentFirst posts
            itemTpl <- loadBody "templates/postitem.html"
            list <- applyTemplateList itemTpl postCtx sorted
            makeItem list
                >>= loadAndApplyTemplate "templates/posts.html" allPostsCtx
                >>= loadAndApplyTemplate "templates/default.html" allPostsCtx
                >>= relativizeUrls
                >>= deIndexUrls

    -- Index
    create ["index.html"] $ do
        route idRoute
        compile $ do
            posts <- loadAll "posts/*"
            sorted <- take 10 <$> recentFirst posts
            itemTpl <- loadBody "templates/postitem.html"
            list <- applyTemplateList itemTpl postCtx sorted
            makeItem list
                >>= loadAndApplyTemplate "templates/index.html" (homeCtx tags list)
                >>= loadAndApplyTemplate "templates/default.html" (homeCtx tags list)
                >>= relativizeUrls
                >>= deIndexUrls


    -- Post tags
    tagsRules tags $ \tag pattern -> do
        let title = "Заметки помеченные “" ++ tag ++ "”"
        route idRoute
        compile $ do
            list <- postList tags pattern recentFirst
            makeItem ""
                >>= loadAndApplyTemplate "templates/posts.html"
                        (constField "title" title `mappend`
                         constField "body" list `mappend`
                         siteCtx)
                >>= loadAndApplyTemplate "templates/default.html"
                        (constField "title" title `mappend`
                         siteCtx)
                >>= relativizeUrls
                >>= deIndexUrls

    match "templates/*" $ compile templateCompiler

    create ["atom.xml"] $ do
        route idRoute
        compile $ do
            let feedCtx = postCtx `mappend` bodyField "description"
            posts <- fmap (take 10) . recentFirst =<< loadAll "posts/*"
            renderAtom myFeedConfiguration feedCtx posts

    create ["sitemap.xml"] $ do
        route   idRoute
        compile $ do
            posts <- loadAll "posts/*"
            let sitemapCtx =
                    listField "posts" postCtx (return posts) <>
                    siteCtx

            makeItem ""
                >>= loadAndApplyTemplate "templates/sitemap.xml" sitemapCtx

--------------------------------------------------------------------------------
-- Find and replace bare youtube links separated by <p></p>.
youtubeFilter :: String -> String
youtubeFilter x = subRegex regex x result
  where
    regex = mkRegex "<p>https?://www\\.youtube\\.com/watch\\?v=([A-Za-z0-9_-]+)</p>"
    result = "<div class=\"video-wrapper\">\
                \<div class=\"video-container\">\
                  \<iframe src=\"https://www.youtube.com/embed/\\1\" title=\"YouTube\" loading=\"lazy\" allow=\"accelerometer; encrypted-media; gyroscope; picture-in-picture; fullscreen\" allowfullscreen></iframe>\
                \</div>\
             \</div>";
--------------------------------------------------------------------------------
applyFilter :: (Monad m, Functor f) => (String-> String) -> f String -> m (f String)
applyFilter transformator str = return $ (fmap $ transformator) str
--------------------------------------------------------------------------------
pandocCustomCompiler :: Bool -> Compiler (Item String)
pandocCustomCompiler withTOC = do
        tmpl <- either (const Nothing) Just <$> unsafeCompiler (
            compileTemplate
            "" $
            "\n$if(toc)$"
            <> "\n<nav id=\"toc\" class=\"toc\" aria-labelledby=\"toc-title\">"
            <> "\n<details class=\"toc__details\">"
            <> "\n<summary class=\"toc__summary\"><span id=\"toc-title\">Содержание</span>"
            <> "<svg class=\"toc__chevron\" viewBox=\"0 0 24 24\" aria-hidden=\"true\"><path d=\"m6 9 6 6 6-6\"/></svg></summary>"
            <> "\n$toc$"
            <> "\n</details>"
            <> "\n</nav>"
            <> "\n$endif$"
            <> "\n$body$"
            )

        let defaultExtensions = writerExtensions defaultHakyllWriterOptions
        let mathExtensions =
                [ Ext_tex_math_dollars
                , Ext_tex_math_double_backslash
                , Ext_latex_macros
                ]
        let newExtensions = foldr enableExtension defaultExtensions mathExtensions

        let writerOptions = defaultHakyllWriterOptions
                { writerExtensions = newExtensions
                , writerMathMethod = MathJax ""
                , writerTableOfContents = withTOC
                , writerTemplate = tmpl
                }

        pandocCompilerWithTransformM
            defaultHakyllReaderOptions
            writerOptions
            (fmap (usingSideNotes . walk wrapTables . walk lazyImages) . walkM graphviz)

--------------------------------------------------------------------------------
-- ```dot (or ```graphviz) blocks become inline SVG at build time.
-- Colours come from the site's CSS, so the diagram follows the theme;
-- `class="accent"` etc. on nodes and edges picks a themed highlight.
-- A diagram that fails to compile keeps its source and shows dot's error.
graphviz :: Block -> Compiler Block
graphviz b@(CodeBlock (i, cls, kvs) src)
    | any (`elem` ["dot", "graphviz"]) cls = do
        (code, out, err) <- unsafeCompiler $
            readProcessWithExitCode "dot"
                [ "-Tsvg"
                -- Sizes are in points (1pt = 4/3 px): 10.5pt is the body's 14px.
                , "-Gbgcolor=transparent", "-Gfontname=Verdana", "-Gfontsize=10.5"
                , "-Nfontname=Verdana", "-Nfontsize=10.5"
                , "-Efontname=Verdana", "-Efontsize=9.75"
                ]
                (T.unpack src)
        let label = maybe [] (\a -> [("role", "img"), ("aria-label", a)]) (lookup "alt" kvs)
        return $ case code of
            ExitSuccess ->
                Div ("", ["diagram", "diagram--graphviz"], label)
                    [RawBlock "html" (prefixIds (i <> hashPrefix src) (stripProlog (T.pack out)))]
            ExitFailure _ ->
                Div ("", ["diagram-failed"], [])
                    [ Para [Str (T.pack ("Graphviz: " ++ takeWhile (/= '\n') err))]
                    , CodeBlock (i, filter (`notElem` ["dot", "graphviz"]) cls, kvs) src
                    ]
    | otherwise = return b
  where
    stripProlog t = snd (T.breakOn "<svg" t)
    hashPrefix t = T.pack ("gv" ++ take 6 (show (hashlazy (encode (T.unpack t)) :: Digest MD5)) ++ "-")
    -- Several diagrams on one page must not share element ids.
    prefixIds p = T.replace "id=\"" ("id=\"" <> p)
                . T.replace "url(#" ("url(#" <> p)
                . T.replace "href=\"#" ("href=\"#" <> p)
graphviz b = return b

--------------------------------------------------------------------------------
-- Wrap every table in a scroll container so wide tables never widen the page.
wrapTables :: Block -> Block
wrapTables t@(Table {}) = Div ("", ["table-wrap"], [("tabindex", "0"), ("role", "region"), ("aria-label", "Таблица")]) [t]
wrapTables b            = b

-- Let the browser defer offscreen images.
lazyImages :: Inline -> Inline
lazyImages (Image (i, cls, kvs) alt target) =
    Image (i, cls, addIfMissing "decoding" "async" (addIfMissing "loading" "lazy" kvs)) alt target
  where addIfMissing k v xs = if any ((== k) . fst) xs then xs else xs ++ [(k, v)]
lazyImages x = x

--------------------------------------------------------------------------------
-- Russian month names in the genitive case: "20 октября 2014".
ruTimeLocale :: TimeLocale
ruTimeLocale = defaultTimeLocale
    { months =
        [ ("января", "янв"), ("февраля", "фев"), ("марта", "мар")
        , ("апреля", "апр"), ("мая", "мая"), ("июня", "июн")
        , ("июля", "июл"), ("августа", "авг"), ("сентября", "сен")
        , ("октября", "окт"), ("ноября", "ноя"), ("декабря", "дек")
        ]
    }

--------------------------------------------------------------------------------
-- Tag links for a post, without Hakyll's English "All pages tagged" titles.
tagLinksField :: String -> Tags -> Context a
tagLinksField key tags = field key $ \item -> do
    ts <- getTags (itemIdentifier item)
    links <- forM ts $ \t -> do
        r <- getRoute (tagsMakeId tags t)
        return $ case r of
            Nothing -> escapeHtml t
            Just u  -> "<a class=\"tag\" rel=\"tag\" href=\"" ++ toUrl u ++ "\">" ++ escapeHtml t ++ "</a>"
    return $ intercalate " " links

-- Escaped copy of the "description" metadata, safe inside an attribute.
metaDescriptionField :: Context a
metaDescriptionField = field "metaDescription" $ \item -> do
    d <- getMetadataField (itemIdentifier item) "description"
    maybe (noResult "no description") (return . escapeHtml) d

renderTagCloud' :: Tags -> Compiler String
renderTagCloud' = renderTags render (intercalate " ")
  where
    render tag url count _ _ =
        "<a class=\"tag\" rel=\"tag\" href=\"" ++ url ++ "\">" ++ escapeHtml tag
        ++ "<span class=\"tag__count\">" ++ show count ++ "</span></a>"

--------------------------------------------------------------------------------
stripIndex :: String -> String
stripIndex url =
    if "index.html" `isSuffixOf` url && startsWithSlashOrDot url
    then take (length url - 10) url
    else url
  where
    startsWithSlashOrDot :: String -> Bool
    startsWithSlashOrDot (c:_) = c == '/' || c == '.'
    startsWithSlashOrDot []    = False

--------------------------------------------------------------------------------
deIndexUrls :: Item String -> Compiler (Item String)
deIndexUrls item = return $ fmap (withUrls stripIndex) item

--------------------------------------------------------------------------------
deIndexedUrlField :: String -> Context a
deIndexedUrlField key = field key
  $ fmap (stripIndex . maybe empty toUrl) . getRoute . itemIdentifier


--------------------------------------------------------------------------------
wordpressRoute :: Routes
wordpressRoute =
    gsubRoute "^posts/[0-9]{4}-[0-9]{2}-[0-9]{2}-" (map replaceWithSlash) `composeRoutes`
    gsubRoute ".markdown$" (const "/index.html")
    where replaceWithSlash c = if c == '-' || c == '_'
                                   then '/'
                                   else c

--------------------------------------------------------------------------------
data SiteConfiguration = SiteConfiguration
    { siteRoot :: String
    , siteGaId :: String
    }

--------------------------------------------------------------------------------
myFeedConfiguration :: FeedConfiguration
myFeedConfiguration = FeedConfiguration
    { feedTitle       = "Непутёвые заметки Димчанского"
    , feedDescription = "Множество непутёвых заметок Димчанского"
    , feedAuthorName  = "Dmitrij Koniajev"
    , feedAuthorEmail = "dimchansky@gmail.com"
    , feedRoot        = "https://dimchansky.github.io"
    }

--------------------------------------------------------------------------------
siteConf :: SiteConfiguration
siteConf = SiteConfiguration
    { siteRoot = "https://dimchansky.github.io"
    , siteGaId = "G-B1YE0YL6FD"
    }
--------------------------------------------------------------------------------      