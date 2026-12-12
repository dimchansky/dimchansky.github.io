{-# LANGUAGE OverloadedStrings #-}

import           Crypto.Hash (Digest, MD5, hashlazy)
import           Control.Applicative
import           Data.Functor ((<$>))
import           Data.Binary (encode)
import           Control.Monad (forM, forM_, filterM, (<=<))
import           Data.Char (toLower, isSpace)
import           Data.Maybe (fromMaybe)
import           Data.Ord (Down (..))
import           System.Environment (lookupEnv)
import           Data.List (isSuffixOf, isPrefixOf, intercalate, tails, nub, sortOn, elemIndex)
import           Data.Monoid (mappend)
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import           Control.Exception (SomeException, try)
import           Data.Time.Clock (nominalDiffTimeToSeconds)
import           Data.Time.Format (TimeLocale (..), defaultTimeLocale, formatTime)
import           Data.Time.Clock.POSIX (getPOSIXTime)
import           GHC.IO.Encoding (utf8, setLocaleEncoding, setFileSystemEncoding, setForeignEncoding)
import Hakyll
import           Text.Pandoc.Options
import           Text.Pandoc.Templates
import           Text.Pandoc.SideNote (usingSideNotes)
import           Text.Pandoc.Extensions (enableExtension)
import           Text.Pandoc.Definition (Pandoc, Block (..), Inline (..), MathType (..), Format (..))
import           Text.Pandoc.Walk (walk, walkM, query)
import           Data.IORef (newIORef, atomicModifyIORef')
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

    -- Drafts (published: false) are left out of the public build; set
    -- SITE_DRAFTS=1 (make build-drafts / watch-site) to preview them.
    showDrafts <- preprocess $ maybe False (not . null) <$> lookupEnv "SITE_DRAFTS"
    let visible pat
            | showDrafts = return pat
            | otherwise  = fromList . map fst . filter (isPublished . snd) <$> getAllMetadata pat
    postsPat    <- visible "posts/*"
    projectsPat <- visible "projects/*"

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
            dateFieldWith ruTimeLocale "shortdate" "%-d %b" `mappend`
            dateField "datetime" "%Y-%m-%d" `mappend`
            draftField `mappend`
            siteCtx
    let tagsCtx tags =
            tagLinksField "prettytags" tags `mappend`
            postCtx
    let homeCtx tags list =
            constField "posts" list `mappend`
            constField "title" "Начало начал" `mappend`
            field "taglist" (\_ -> tagCloud tags) `mappend`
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
    tags <- buildTags (postsPat .||. projectsPat) (fromCapture "tags/*.html")

    let projectCtx =
            deIndexedUrlField "url" `mappend`
            draftField `mappend`
            field "techlist" (techListField tags) `mappend`
            field "techdata" techDataField `mappend`
            siteCtx
    let cardCtx =
            field "cover" coverField `mappend`
            projectCtx

    match "js/*" $ do
        route   idRoute
        compile copyFileCompiler

    match "fonts/*" $ do
        route   idRoute
        compile copyFileCompiler

    match "images/**" $ do
        route   idRoute
        compile copyFileCompiler

    -- Images wider than 800 px also get copies at most 800 and 1600 px wide
    -- for the article; the original stays at its own address for the
    -- full-screen view.
    imageSizes <- preprocess readImageSizes
    let largeImages = fromList [fromFilePath f | (f, (w, _)) <- M.toList imageSizes, w > smallImageWidth]
    forM_ imageVariantWidths $ \w ->
        match largeImages $ version ("w" ++ show w) $ do
            route $ customRoute (imageVariantPath w . toFilePath)
            compile (resizedImage w)

    match "css/**.scss" $ do
        route   $ setExtension ".min.css"
        compile $ getResourceString >>=
            withItemBody (unixFilter "sass" ["--stdin", "--style=compressed"])

    match postsPat $ do
        route wordpressRoute
        compile $ do
            underlying <- getUnderlying
            toc <- getMetadataField underlying "toc"
            pandocCustomCompiler imageSizes (maybe False (\bool -> bool == "true") toc)
                >>= applyFilter youtubeFilter
                >>= loadAndApplyTemplate "templates/post.html"        (tagsCtx tags)
                >>= loadAndApplyTemplate "templates/comments.html"    (tagsCtx tags)
                >>= loadAndApplyTemplate "templates/default.html"     (tagsCtx tags)
                >>= relativizeUrls
                >>= deIndexUrls

    -- Render posts list
    create ["posts.html"] $ do
        route idRoute
        compile $ do
            posts <- loadAll postsPat
            years <- groupByYear =<< recentFirst posts
            let yearCtx =
                    field "year" (return . fst . itemBody) `mappend`
                    constField "yearh" "h2" `mappend`
                    listFieldWith "posts" postCtx (return . snd . itemBody)
                ctx = listField "years" yearCtx (return years) `mappend` allPostsCtx
            makeItem ""
                >>= loadAndApplyTemplate "templates/posts.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls
                >>= deIndexUrls

    -- Index
    -- The home page: recent notes by year, the newest projects, the tag cloud.
    create ["index.html"] $ do
        route idRoute
        compile $ do
            posts <- loadAll postsPat
            sorted <- take 10 <$> recentFirst posts
            years <- groupByYear sorted
            projects <- loadAllSnapshots projectsPat "content"
            newest <- take 4 <$> newestProjects projects
            let yearCtx =
                    field "year" (return . fst . itemBody) `mappend`
                    constField "yearh" "h3" `mappend`
                    listFieldWith "posts" postCtx (return . snd . itemBody)
                thumbCtx =
                    field "thumb" (fmap (thumbnail imageSizes) . coverField) `mappend`
                    cardCtx
                ctx = listField "years" yearCtx (return years) `mappend`
                      listField "projects" thumbCtx (return newest) `mappend`
                      homeCtx tags ""
            makeItem ""
                >>= loadAndApplyTemplate "templates/index.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls
                >>= deIndexUrls


    -- All tags, topics and technologies apart, sized by how much they gather.
    create ["tags/index.html"] $ do
        route idRoute
        compile $ do
            let ctx = constField "title" "Метки" `mappend`
                      field "taglist" (\_ -> tagCloud tags) `mappend`
                      siteCtx
            makeItem ""
                >>= loadAndApplyTemplate "templates/tags.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls
                >>= deIndexUrls

    -- Post tags
    tagsRules tags $ \tag pattern -> do
        let title = "Метка «" ++ tag ++ "»"
        route idRoute
        compile $ do
            -- A tag gathers both notes and projects.
            postsHtml <- postList tags (pattern .&&. postsPat) recentFirst
            projectTpl <- loadBody "templates/projectitem.html"
            projects <- sortOn itemIdentifier <$> loadAll (pattern .&&. projectsPat)
            projectsHtml <- applyTemplateList projectTpl projectCtx projects
            let nonEmpty key v = if null v then mempty else constField key v
            makeItem ""
                >>= loadAndApplyTemplate "templates/tag.html"
                        (constField "title" title `mappend`
                         nonEmpty "posts" postsHtml `mappend`
                         nonEmpty "projects" projectsHtml `mappend`
                         siteCtx)
                >>= loadAndApplyTemplate "templates/default.html"
                        (constField "title" title `mappend`
                         siteCtx)
                >>= relativizeUrls
                >>= deIndexUrls

    -- Projects: one page per projects/<slug>.markdown at /projects/<slug>/,
    -- and /projects/ with cards grouped in the order projects.markdown lists.
    match projectsPat $ do
        route $ gsubRoute "\\.markdown$" (const "/index.html")
        compile $ do
            related <- relatedPosts postsPat =<< getUnderlying
            let ctx = (if null related then mempty else listField "related" postCtx (return related))
                      `mappend` projectCtx
            pandocCustomCompiler imageSizes False
                >>= applyFilter youtubeFilter
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate "templates/project.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls
                >>= deIndexUrls

    match "projects.markdown" $ do
        route $ constRoute "projects/index.html"
        compile $ do
            order <- maybe [] splitComma <$> (getUnderlying >>= (`getMetadataField` "groups"))
            projects <- loadAllSnapshots projectsPat "content"
            groups <- groupProjects order projects
            let groupCtx =
                    field "name" (return . fst . itemBody) `mappend`
                    listFieldWith "projects" cardCtx (return . snd . itemBody)
                ctx = listField "groups" groupCtx (return groups) `mappend` siteCtx
            pandocCustomCompiler imageSizes False
                >>= loadAndApplyTemplate "templates/projects.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls
                >>= deIndexUrls

    match "templates/*" $ compile templateCompiler

    create ["atom.xml"] $ do
        route idRoute
        compile $ do
            let feedCtx = postCtx `mappend` bodyField "description"
            posts <- fmap (take 10) . recentFirst =<< loadAll postsPat
            renderAtom myFeedConfiguration feedCtx posts

    create ["sitemap.xml"] $ do
        route   idRoute
        compile $ do
            posts <- loadAll postsPat
            projects <- loadAll projectsPat
            let sitemapCtx =
                    listField "posts" postCtx (return posts) <>
                    listField "projects" projectCtx (return projects) <>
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
pandocCustomCompiler :: M.Map FilePath (Int, Int) -> Bool -> Compiler (Item String)
pandocCustomCompiler imageSizes withTOC = do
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
            (fmap (usingSideNotes . walk wrapTables . walk (lazyImages . responsiveImage imageSizes)) . (katexMath <=< walkM graphviz))

--------------------------------------------------------------------------------
-- $...$ and $$...$$ formulas are rendered by KaTeX at build time
-- (tools/katex-render.js, one node run per page), so readers get finished
-- HTML and need only KaTeX's stylesheet and fonts, not its scripts.
katexMath :: Pandoc -> Compiler Pandoc
katexMath doc
    | null formulas = return doc
    | otherwise = do
        (code, out, err) <- unsafeCompiler $
            readProcessWithExitCode "node" ["tools/katex-render.js"] input
        let rendered = splitOnNul out
        if code /= ExitSuccess || length rendered /= length formulas
            then fail ("KaTeX failed: " ++ err)
            else unsafeCompiler $ do
                rest <- newIORef rendered
                let swap (Math t _) = do
                        html <- atomicModifyIORef' rest (\(h : hs) -> (hs, h))
                        let cls = case t of DisplayMath -> "math display"; InlineMath -> "math inline"
                        return (RawInline (Format "html")
                                    (T.pack ("<span class=\"" ++ cls ++ "\">" ++ html ++ "</span>")))
                    swap i = return i
                walkM swap doc
  where
    formulas = query (\i -> case i of Math t tex -> [(t, tex)]; _ -> []) doc
    input = intercalate "\0" [kind t : T.unpack tex | (t, tex) <- formulas]
    kind DisplayMath = 'D'
    kind InlineMath  = 'I'
    splitOnNul s = case break (== '\0') s of
        (a, [])       -> [a]
        (a, _ : rest) -> a : splitOnNul rest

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
                , "-Gbgcolor=transparent", "-Gfontname=Golos Text", "-Gfontsize=10.5"
                , "-Nfontname=Golos Text", "-Nfontsize=10.5"
                , "-Efontname=Golos Text", "-Efontsize=9.75"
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
-- Drafts: `published: false` in the front matter.
isPublished :: Metadata -> Bool
isPublished m = maybe True ((/= "false") . map toLower . trimSpace) (lookupString "published" m)

draftField :: Context a
draftField = field "draft" $ \item -> do
    m <- getMetadata (itemIdentifier item)
    if isPublished m then noResult "published" else return "true"

trimSpace :: String -> String
trimSpace = f . f where f = reverse . dropWhile isSpace

splitComma :: String -> [String]
splitComma = filter (not . null) . map trimSpace . go
  where go str = case break (== ',') str of
                   (a, [])       -> [a]
                   (a, _ : rest) -> a : go rest

-- A project's tags as chips linking to the tag page; on /projects/ the
-- script turns them into an in-page filter (data-tech).
techListField :: Tags -> Item a -> Compiler String
techListField tags item = do
    t <- getTags (itemIdentifier item)
    if null t then noResult "no tags" else concat <$> mapM chip t
  where
    chip x = do
        r <- getRoute (tagsMakeId tags x)
        return $ "<li><a class=\"chip\" data-tech=\"" ++ escapeHtml (map toLower x)
              ++ "\" href=\"" ++ maybe "#" toUrl r ++ "\">" ++ escapeHtml x ++ "</a></li>"

-- Lower-cased technologies of a card, for the filter on /projects/.
techDataField :: Item a -> Compiler String
techDataField item = do
    t <- getTags (itemIdentifier item)
    return $ escapeHtml (unwords (map (map toLower) t))

-- A card's cover: the "cover" field, else the first image of the page, else
-- the thumbnail of its first YouTube video.
coverField :: Item String -> Compiler String
coverField item = do
    c <- getMetadataField (itemIdentifier item) "cover"
    maybe (noResult "no cover") return (maybe (firstImage (itemBody item)) Just c)

firstImage :: String -> Maybe String
firstImage s = case [x | x <- tails s, "<img" `isPrefixOf` x || "youtube.com/embed/" `isPrefixOf` x] of
    [] -> Nothing
    (x : _)
        | "<img" `isPrefixOf` x -> attr "src=\"" (takeWhile (/= '>') x)
        | otherwise ->
            let vid = takeWhile (`notElem` ("\"?&/<" :: String)) (drop (length ("youtube.com/embed/" :: String)) x)
            in Just ("https://img.youtube.com/vi/" ++ vid ++ "/hqdefault.jpg")
  where
    attr key tag = case [drop (length key) t | t <- tails tag, key `isPrefixOf` t] of
        (v : _) -> Just (takeWhile (/= '"') v)
        []      -> Nothing

-- Notes sharing a tag with the project.
relatedPosts :: Pattern -> Identifier -> Compiler [Item String]
relatedPosts pat ident = do
    topics <- getTags ident
    if null topics then return [] else do
        posts <- loadAll pat
        matching <- filterM (\p -> any (`elem` topics) <$> getTags (itemIdentifier p)) posts
        recentFirst matching

-- Notes grouped by year, newest year first; order inside is kept.
groupByYear :: [Item String] -> Compiler [Item (String, [Item String])]
groupByYear items = do
    dated <- forM items $ \i -> do
        t <- getItemUTC ruTimeLocale (itemIdentifier i)
        return (formatTime ruTimeLocale "%Y" t, i)
    let years = nub (map fst dated)
    return [ Item (fromFilePath ("years/" ++ y)) (y, [i | (y', i) <- dated, y' == y]) | y <- years ]

-- Projects by year, newest first, then by title.
newestProjects :: [Item String] -> Compiler [Item String]
newestProjects items = do
    keyed <- forM items $ \i -> do
        y <- fromMaybe "" <$> getMetadataField (itemIdentifier i) "year"
        t <- fromMaybe "" <$> getMetadataField (itemIdentifier i) "title"
        return ((Down y, map toLower t), i)
    return (map snd (sortOn fst keyed))

-- A small copy of a local image when one is built (for thumbnails).
thumbnail :: M.Map FilePath (Int, Int) -> String -> String
thumbnail sizes url
    | "/images/" `isPrefixOf` url
    , Just (w, _) <- M.lookup (drop 1 url) sizes
    , w > smallImageWidth = "/" ++ imageVariantPath smallImageWidth (drop 1 url)
    | otherwise = url

-- Group project cards by their "group" field, in the given order; newest first
-- inside a group.
groupProjects :: [String] -> [Item String] -> Compiler [Item (String, [Item String])]
groupProjects order items = do
    tagged <- forM items $ \i -> do
        g <- fromMaybe "Разное" <$> getMetadataField (itemIdentifier i) "group"
        y <- fromMaybe "" <$> getMetadataField (itemIdentifier i) "year"
        t <- fromMaybe "" <$> getMetadataField (itemIdentifier i) "title"
        return (g, (Down y, t), i)
    let rank g = (fromMaybe (length order) (elemIndex g order), g)
        names = sortOn rank (nub [g | (g, _, _) <- tagged])
    return [ Item (fromFilePath ("projects/group/" ++ g))
                  (g, [i | (_, _, i) <- sortOn (\(_, k, _) -> k) [x | x@(g', _, _) <- tagged, g' == g]])
           | g <- names ]

--------------------------------------------------------------------------------
-- Wrap every table in a scroll container so wide tables never widen the page.
wrapTables :: Block -> Block
wrapTables t@(Table {}) = Div ("", ["table-wrap"], [("tabindex", "0"), ("role", "region"), ("aria-label", "Таблица")]) [t]
wrapTables b            = b

-- Let the browser defer offscreen images.
--------------------------------------------------------------------------------
-- Images: an article shows a copy at most 1600 px wide, the browser picks the
-- 800 or 1600 px one, and a click opens the original (data-full).
smallImageWidth :: Int
smallImageWidth = 800

imageVariantWidths :: [Int]
imageVariantWidths = [800, 1600]

-- images/a/b.jpg -> images/w800/a/b.jpg
imageVariantPath :: Int -> FilePath -> FilePath
imageVariantPath w f = "images/w" ++ show w ++ drop (length ("images" :: String)) f

isRasterImage :: FilePath -> Bool
isRasterImage f = any (`isSuffixOf` map toLower f) [".jpg", ".jpeg", ".png"]

-- Width and height of every raster image as it is shown (EXIF rotation
-- applied), from vipsheader. Without vips the map is empty and images are
-- left as they are.
readImageSizes :: IO (M.Map FilePath (Int, Int))
readImageSizes = do
    files <- filter isRasterImage <$> getRecursiveContents (const (return False)) "images"
    sizes <- forM files $ \f -> do
        let path = "images/" ++ f
        r <- try (readProcessWithExitCode "vipsheader" ["-a", path] "") :: IO (Either SomeException (ExitCode, String, String))
        return $ case r of
            Right (ExitSuccess, out, _) -> (,) path <$> headerSize out
            _ -> Nothing
    return (M.fromList [s | Just s <- sizes])
  where
    headerSize out =
        let field k = case [drop (length k + 2) l | l <- lines out, (k ++ ": ") `isPrefixOf` l] of
                (v : _) | [(n, _)] <- reads v -> Just (n :: Int)
                _ -> Nothing
        in do
            w <- field "width"
            h <- field "height"
            let o = fromMaybe 1 (field "orientation")
            return (if o >= 5 && o <= 8 then (h, w) else (w, h))

resizedImage :: Int -> Compiler (Item LBS.ByteString)
resizedImage w = do
    src <- getResourceFilePath
    let png = ".png" `isSuffixOf` map toLower src
        ext = if png then ".png" else ".jpg"
        opts = if png then "[compression=9,strip]" else "[Q=80,strip,optimize_coding,interlace]"
    TmpFile tmp <- newTmpFile ("w" ++ show w ++ ext)
    (code, _, err) <- unsafeCompiler $ readProcessWithExitCode "vips"
        ["thumbnail", src, tmp ++ opts, show w, "--height", "100000", "--size", "down"] ""
    case code of
        -- Re-encoding a small PNG can make it bigger; then serve the original.
        ExitSuccess -> do
            (copy, orig) <- unsafeCompiler ((,) <$> BS.readFile tmp <*> BS.readFile src)
            makeItem (LBS.fromStrict (if BS.length copy < BS.length orig then copy else orig))
        _ -> fail ("vips thumbnail " ++ src ++ ": " ++ err)

-- Local raster images get their size (no layout jump while loading), the
-- original's address for the viewer, and for large ones a srcset of copies.
responsiveImage :: M.Map FilePath (Int, Int) -> Inline -> Inline
responsiveImage sizes (Image (i, cls, kvs) alt (url, title))
    | "/images/" `T.isPrefixOf` url
    , Just (w, h) <- M.lookup key sizes =
        let large = w > smallImageWidth
            variant n = T.pack ("/" ++ imageVariantPath n key)
            -- A copy is never wider than the original.
            shown n = T.pack (show (min w n))
            extra = [ ("width", T.pack (show w)), ("height", T.pack (show h)), ("data-full", url) ]
                 ++ (if large
                        then [ ("srcset", T.intercalate ", " [variant n <> " " <> shown n <> "w" | n <- imageVariantWidths])
                             , ("sizes", "(min-width: 48rem) 40.5rem, 100vw") ]
                        else [])
            kvs' = kvs ++ [kv | kv@(k, _) <- extra, k `notElem` map fst kvs]
        in Image (i, cls, kvs') alt (if large then variant (last imageVariantWidths) else url, title)
  where key = T.unpack (T.drop 1 url)
responsiveImage _ x = x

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

-- A word cloud: the more entries a tag gathers, the bigger and bolder it is
-- (log scale). The biggest tags sit in the middle of the run, smaller ones
-- towards both ends; the colour comes from the tag's name, so it is stable.
tagCloud :: Tags -> Compiler String
tagCloud tags = do
    let counts = [(t, length ids) | (t, ids) <- tagsMap tags]
        ns = map snd counts
        lo = fromIntegral (minimum (1 : ns)) :: Double
        hi = fromIntegral (maximum (1 : ns)) :: Double
        weight n | hi <= lo  = 0.5
                 | otherwise = (log (fromIntegral n) - log lo) / (log hi - log lo)
        -- Largest first, then dealt alternately to the left and right ends.
        ranked = sortOn (\(t, n) -> (Down n, t)) counts
        centred = reverse [x | (i, x) <- zip [0 :: Int ..] ranked, even i]
               ++ [x | (i, x) <- zip [0 :: Int ..] ranked, odd i]
        colour t = 1 + sum (map fromEnum t) `mod` 5
        item (t, n) = do
            r <- getRoute (tagsMakeId tags t)
            let w = weight n
                label = t ++ ": " ++ show n ++ " " ++ entries n
            return $ "<li><a class=\"word word--c" ++ show (colour t) ++ "\" rel=\"tag\""
                ++ " style=\"--w:" ++ show (fromIntegral (round (w * 100) :: Int) / 100 :: Double) ++ "\""
                ++ " href=\"" ++ maybe "#" toUrl r ++ "\" title=\"" ++ escapeHtml label
                ++ "\" aria-label=\"" ++ escapeHtml label ++ "\">" ++ escapeHtml t ++ "</a></li>"
    items <- mapM item centred
    return ("<ul class=\"word-cloud\">" ++ concat items ++ "</ul>")
  where
    entries n | n `mod` 10 == 1 && n `mod` 100 /= 11 = "запись"
              | n `mod` 10 `elem` [2, 3, 4] && n `mod` 100 `notElem` [12, 13, 14] = "записи"
              | otherwise = "записей"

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