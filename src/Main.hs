module Main where

import qualified Graphics.Gloss.Interface.IO.Game as G
import           Def
import           Parser
import           System.IO
import           System.Exit
import           Data.Maybe (isNothing)
import           Util (fstOf3)

-- playIO
play :: G.Display -> G.Color -> Int -> world -> (world -> G.Picture) -> (G.SpecialKey -> world -> IO world) -> IO ()
play window color fps world dw he = G.playIO window color fps world dwIO heIO tsIO
      where dwIO x                                          = return $ dw x
            heIO (G.EventKey (G.SpecialKey s) G.Down _ _) w = he s w
            heIO _ w                                        = return w 
            tsIO _ w                                        = return w

-- handles pressed keys for a given game 
-- UDLR  -> jumps to corresponding adjacent tile
-- enter -> jumps to first red tile (useful if game grid is not adjacent)
-- space -> inverts the tile the cursor is on and all tiles adjacent to it
-- other -> does nothing, but avoids crash
handleKey :: G.SpecialKey -> Game Wgt -> Game Wgt
handleKey k g@(Game grid score c) = case k of
                                         G.KeyUp    -> changefocus g (0,1)
                                         G.KeyDown  -> changefocus g (0,-1)
                                         G.KeyLeft  -> changefocus g (-1,0)
                                         G.KeyRight -> changefocus g (1,0)
                                         G.KeyEnter -> Game grid score newc
                                                           where newc = setCursor c $ getPos . head . filter (\t -> color t == Red) $ tiles grid
                                         G.KeySpace -> Game invertTiles (score+1) c
                                                           where invertTiles = transform grid (\x -> getPos x `elem` (coord : adjacent grid coord)) invert
                                                                 coord       = getPos c 
                                         _          -> g

-- handles game transition when a key is pressed
-- tab   -> restarts the current level
-- esc   -> exits the game
-- other -> check the status of the level after handleKey:
--            -> if it is solved, return the next level (or exit if it was the last level)
--            -> if not, return the level in the new state
handler :: G.SpecialKey -> GameState -> IO GameState
handler k (game,l,i) | k == G.KeyTab                     = return (games l !! i,l,i)
                     | isSolved newgame && not endLevel  = return (games l !! (i+1),l,i+1)
                     | isSolved newgame || k == G.KeyEsc = exitSuccess
                     | otherwise                         = return (newgame,l,i)
                     where newgame  = handleKey k game
                           endLevel = (i+1) == length (games l)

-- changes cursor based on coordinate difference if it results in a valid coordinate
changefocus :: Game Wgt -> Coord -> Game Wgt
changefocus (Game grid score c) (difx,dify) = let (x,y)    = getPos c
                                                  newcoord = (x+difx,y+dify)
                                                  adaptedc = if isNothing (get grid newcoord) then c else setCursor c newcoord
                                              in Game grid score adaptedc

-- checks if a game is solved
isSolved :: Game Wgt -> Bool 
isSolved (Game grid _ _) = all (==White) $ fmap color grid 

-- sets window
window :: G.Display
window = G.InWindow "Wayout" (500,500) (200,200)

-- main
main :: IO ()
main = do handle <- openFile "levels.txt" ReadMode
          contents <- hGetContents handle
          let levels = parse parseLevels contents
          play window (G.greyN 0.8) 3 (head (games levels),levels,0) (draw . fstOf3) handler
          hClose handle

