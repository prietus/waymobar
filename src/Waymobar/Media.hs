-- | Media players through MPRIS (Spotify, Firefox, Chromium, mpv with
-- mpv-mpris, VLC, ...) on the session bus. Updates as players change;
-- shows the playing player, or else the one that changed last.
module Waymobar.Media
  ( Media (..)
  , PlaybackStatus (..)
  , mpris
  , mprisHover
  , MediaControl (..)
  , mediaControl
  ) where

import Control.Concurrent (forkIO)
import qualified Control.Exception as E
import Control.Monad
import Data.IORef
import Data.Bits (xor)
import Data.List (foldl', isPrefixOf, sortOn, stripPrefix)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Word (Word64)
import Numeric (readHex, showHex)
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import Waymobar.Core
import Waymobar.DBus

data PlaybackStatus = Playing | Paused | Stopped
  deriving (Eq, Show)

data Media = Media
  { mediaPlayer :: String          -- ^ e.g. "spotify", "firefox"
  , mediaStatus :: PlaybackStatus
  , mediaTitle  :: String
  , mediaArtist :: String          -- ^ the artists, joined with ", "
  , mediaAlbum  :: String
  , mediaArtUrl :: String          -- ^ the cover, as the player gives it (@file://@, @https://@...; may be empty)
  } deriving (Eq, Show)

data Player = Player
  { plName  :: String   -- ^ org.mpris.MediaPlayer2.foo
  , plOwner :: String   -- ^ unique name, to match signals
  , plMedia :: Media
  , plStamp :: Int      -- ^ when it last changed, to pick a player
  }

-- | What the default clicks do on the shown player.
data MediaControl = PlayPause | Next | Previous | Stop
  deriving (Eq, Show)

prefix, playerPath, playerIface :: String
prefix = "org.mpris.MediaPlayer2."
playerPath = "/org/mpris/MediaPlayer2"
playerIface = "org.mpris.MediaPlayer2.Player"

-- | The current media player, formatted by the function (which should
-- 'Waymobar.Widgets.escape' titles). Hidden without players, or when the
-- function returns "". Left click: play/pause; right click: next; middle
-- click: previous.
--
-- > mpris (\m -> (if mediaStatus m == Playing then "▶ " else "⏸ ")
-- >             ++ escape (shorten 40 (mediaArtist m ++ " - " ++ mediaTitle m)))
mpris :: (Media -> String) -> Widget
mpris fmt = mprisWith fmt Nothing

-- | Like 'mpris', with a popover while the pointer is on it: the cover
-- of what is playing (when the player gives one) and, beside it, the
-- markup of the second function (no markup if it returns "").
--
-- > mprisHover (\m -> "♪ " ++ escape (mediaTitle m))
-- >            (\m -> "<b>" ++ escape (mediaTitle m) ++ "</b>\n" ++ escape (mediaArtist m))
--
-- A cover on the web is fetched once with @curl@ and kept in
-- @~/.cache/waymobar/art@ (the last 64).
mprisHover :: (Media -> String) -> (Media -> String) -> Widget
mprisHover fmt hover = mprisWith fmt (Just hover)

mprisWith :: (Media -> String) -> Maybe (Media -> String) -> Widget
mprisWith fmt mhover = Widget $ \env -> do
  arts <- newIORef (M.empty :: M.Map String (Maybe FilePath))
  players <- newIORef (M.empty :: M.Map String Player)
  stamp <- newIORef (0 :: Int)
  busRef <- newIORef Nothing
  void $ forkIO $ do
    r <- E.try (start env players stamp)
    case r of
      Left e -> hPutStrLn stderr ("waymobar: mpris disabled: " ++ show (e :: E.SomeException))
      Right bus -> writeIORef busRef (Just bus)
  pure $ \_ -> do
    ps <- readIORef players
    mb <- readIORef busRef
    case (pick (M.elems ps), mb) of
      (Just p, Just bus) -> do
        let m = fmt (plMedia p)
            b = (block m) { blockOnClick = Just (click bus p) }
        case mhover of
          _ | null m -> pure []
          Nothing -> pure [b]
          Just hover -> do
            cover <- artFile env arts (mediaArtUrl (plMedia p))
            let h = hover (plMedia p)
            pure [ b { blockHoverMarkup = if null h then Nothing else Just h
                     , blockHoverImage = IconFile <$> cover } ]
      _ -> pure []
  where
    click bus p c = case clickButton c of
      LeftButton -> mediaControl' bus p PlayPause
      RightButton -> mediaControl' bus p Next
      MiddleButton -> mediaControl' bus p Previous
      _ -> pure ()

-- | The file with the cover at that URL, once there is one: a @file://@
-- URL (or a path) is that file; one on the web is fetched in the
-- background, and the bar is redrawn when it has arrived.
artFile :: BarEnv -> IORef (M.Map String (Maybe FilePath)) -> String -> IO (Maybe FilePath)
artFile _ _ "" = pure Nothing
artFile env arts url = do
  known <- atomicModifyIORef' arts $ \m -> case M.lookup url m of
    Just r -> (m, Just r)
    -- a few covers are enough: players change them with every song
    Nothing -> (M.insert url Nothing (if M.size m > 64 then M.empty else m), Nothing)
  case known of
    Just r -> pure r
    Nothing -> do
      void $ forkIO $ do
        r <- E.try @E.SomeException (resolve url)
        case r of
          Right (Just f) -> atomicModifyIORef' arts (\m -> (M.insert url (Just f) m, ())) >> redraw env
          _ -> pure ()
      pure Nothing
  where
    resolve u
      | Just p <- stripPrefix "file://" u = existing (unescape p)
      | "/" `isPrefixOf` u = existing u
      | "http://" `isPrefixOf` u || "https://" `isPrefixOf` u = do
          dir <- getXdgDirectory XdgCache "waymobar/art"
          createDirectoryIfMissing True dir
          let file = dir </> urlHash u
          have <- doesFileExist file
          if have then pure (Just file) else do
            prune dir
            (ec, _, _) <- readProcessWithExitCode "curl"
              ["-sfL", "--max-time", "20", "--max-filesize", "10000000", "-A", "waymobar", "-o", file ++ ".part", "--", u] ""
            if ec == ExitSuccess
              then renameFile (file ++ ".part") file >> pure (Just file)
              else removePathForcibly (file ++ ".part") >> pure Nothing
      | otherwise = pure Nothing
    existing p = (\e -> if e then Just p else Nothing) <$> doesFileExist p
    -- keep the newest covers only
    prune dir = do
      names <- listDirectory dir
      when (length names > 64) $ do
        stamped <- forM names $ \n -> (\t -> (t, n)) <$> getModificationTime (dir </> n)
        forM_ (drop 32 (sortOn Down stamped)) $ \(_, n) -> removePathForcibly (dir </> n)
    unescape ('%' : a : b : rest) | [(n, "")] <- readHex [a, b] = toEnum n : unescape rest
    unescape (c : rest) = c : unescape rest
    unescape [] = []

-- | A name for the file of a URL (FNV-1a, 64 bits).
urlHash :: String -> String
urlHash u = showHex (foldl' (\h c -> (h `xor` fromIntegral (fromEnum c)) * 1099511628211) (14695981039346656037 :: Word64) u) ""

-- | Playing players first, then the most recently changed.
pick :: [Player] -> Maybe Player
pick = listToMaybe . sortOn (\p -> (mediaStatus (plMedia p) /= Playing, Down (plStamp p)))

mediaControl' :: Bus -> Player -> MediaControl -> IO ()
mediaControl' bus p ctl = void $ call bus (plName p) playerPath playerIface (show ctl) []

-- | Send a command to the player that 'mpris' would show (for key
-- bindings, run @waymobar@'s own widget clicks instead when possible).
mediaControl :: MediaControl -> IO ()
mediaControl ctl = do
  bus <- connectSession
  names <- playerNames bus
  ps <- mapMaybe id <$> mapM (\(i, n) -> fmap (\m -> Player n n m i) <$> fetch bus n) (zip [0 ..] names)
  forM_ (pick ps) $ \p -> mediaControl' bus p ctl

start :: BarEnv -> IORef (M.Map String Player) -> IORef Int -> IO Bus
start env players stamp = do
  bus <- connectSession
  let refreshName name owner = do
        mm <- fetch bus name
        n <- atomicModifyIORef' stamp (\x -> (x + 1, x + 1))
        atomicModifyIORef' players $ \ps -> case mm of
          Nothing -> (M.delete name ps, ())
          Just m -> (M.insert name (Player name owner m n) ps, ())
        redraw env
      ownerOf name = do
        r <- call bus "org.freedesktop.DBus" "/org/freedesktop/DBus" "org.freedesktop.DBus" "GetNameOwner" [VString name]
        pure $ case r of
          Right [VString o] -> o
          _ -> name
  setHandler bus $ \m -> case (msgType m, msgInterface m, msgMember m, msgBody m) of
    (Signal, Just "org.freedesktop.DBus", Just "NameOwnerChanged", [VString name, VString _, VString new])
      | prefix `isPrefixOf` name ->
          if null new
            then atomicModifyIORef' players (\ps -> (M.delete name ps, ())) >> redraw env
            else refreshName name new
    (Signal, Just "org.freedesktop.DBus.Properties", Just "PropertiesChanged", VString i : _)
      | i == playerIface, Just sender <- msgSender m -> do
          ps <- readIORef players
          forM_ [ p | p <- M.elems ps, plOwner p == sender ] $ \p -> refreshName (plName p) sender
    _ -> pure ()
  addMatch bus ("type='signal',sender='org.freedesktop.DBus',member='NameOwnerChanged',arg0namespace='org.mpris.MediaPlayer2'")
  addMatch bus ("type='signal',interface='org.freedesktop.DBus.Properties',member='PropertiesChanged',path='" ++ playerPath ++ "'")
  names <- playerNames bus
  forM_ names $ \name -> ownerOf name >>= refreshName name
  pure bus

playerNames :: Bus -> IO [String]
playerNames bus = do
  r <- call bus "org.freedesktop.DBus" "/org/freedesktop/DBus" "org.freedesktop.DBus" "ListNames" []
  pure $ case r of
    Right [VArray _ ns] -> [ n | VString n <- ns, prefix `isPrefixOf` n ]
    _ -> []

-- | A player's state; Nothing if it does not answer.
fetch :: Bus -> String -> IO (Maybe Media)
fetch bus name = do
  r <- call bus name playerPath "org.freedesktop.DBus.Properties" "GetAll" [VString playerIface]
  pure $ case r of
    Right [d] ->
      let meta = fromMaybe (VArray TVariant []) (dictLookup "Metadata" d)
          str k = fromMaybe "" (dictLookup k meta >>= valueString)
          artists = case dictLookup "xesam:artist" meta of
            Just (VArray _ as) -> [ a | VString a <- map fromVariant as ]
            Just v | Just a <- valueString v -> [a]
            _ -> []
          status = case dictLookup "PlaybackStatus" d >>= valueString of
            Just "Playing" -> Playing
            Just "Paused" -> Paused
            _ -> Stopped
      in Just Media
           { mediaPlayer = takeWhile (/= '.') (drop (length prefix) name)
           , mediaStatus = status
           , mediaTitle = str "xesam:title"
           , mediaArtist = joinWith ", " artists
           , mediaAlbum = str "xesam:album"
           , mediaArtUrl = str "mpris:artUrl"
           }
    _ -> Nothing
  where
    joinWith sep = foldr1' (\a b -> a ++ sep ++ b)
    foldr1' _ [] = ""
    foldr1' f xs = foldr1 f xs
