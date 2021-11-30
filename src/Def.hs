module Def where

import qualified Graphics.Gloss.Interface.Pure.Game as G

-- Data types --

data Color = Red | White deriving (Eq, Show)

type Coord = (Int, Int)

type Count = Int

data Tile = STile { tilePos :: Coord, color :: Color }
          | HTile { tilePos :: Coord, color :: Color }
          deriving Show

data WayoutGrid t = SGrid { tiles :: [t] } | HGrid { tiles :: [t] } deriving Show

data Game g = Game g Count Cursor deriving (Show)

newtype Levels a = Levels { games :: [Game a] }

type Wgt = WayoutGrid Tile

type GameState = (Game Wgt,Levels Wgt,Int)

data Cursor = HCursor { curPos :: Coord } | SCursor { curPos :: Coord } deriving Show

-- changes the coordinates of a cursor
setCursor :: Cursor -> Coord -> Cursor
setCursor (HCursor _) = HCursor
setCursor (SCursor _) = SCursor
 
-- Typeclasses with instances --

class Invertable t where
   invert :: t -> t

instance Invertable Tile where
   invert (STile x Red)   = STile x White
   invert (STile x White) = STile x Red
   invert (HTile x Red)   = HTile x White
   invert (HTile x White) = HTile x Red

class Positionable p where
   getPos :: p -> Coord

instance Positionable Tile where
   getPos = tilePos

instance Positionable Cursor where
   getPos = curPos

class Dimensionable d where
   getDim :: d -> (Float,Float)

instance (Positionable t) => Dimensionable (WayoutGrid t) where
   getDim grid = (xmax,ymax)
                  where xmax = fromIntegral $ foldr (max . fst . getPos) 0 grid
                        ymax = fromIntegral $ foldr (max . snd . getPos) 0 grid

class Drawable d where
   draw :: d -> G.Picture

instance Drawable Tile where
   draw (HTile coord c) = G.Translate xnew ynew hex
                  where path        = [(width/2,-hexSide/2),(width/2,hexSide/2),(0,height/2),(-width/2,hexSide/2),(-width/2,-hexSide/2),(0,-height/2)]
                        subhex      = G.Color (colorToGloss c) $ G.Polygon path
                        hex         = G.Pictures [subhex, G.lineLoop path]
                        (xnew,ynew) = hexCoord coord
   draw (STile coord c) = G.Translate xnew ynew square
                  where subsquare   = G.Color (colorToGloss c) $ G.rectangleSolid width height
                        square      = G.Pictures [subsquare, G.rectangleWire width height]
                        (xnew,ynew) = squareCoord coord

-- constants for drawing
height, width, hexSide :: Float
height  = 50
width   = 50
hexSide = 30

-- links Color datatype to corresponding Gloss color
colorToGloss :: Color -> G.Color
colorToGloss Red   = G.red
colorToGloss White = G.white

-- converts Coord coordinates to Gloss coordinates 
squareCoord, hexCoord :: Coord -> (Float,Float)
squareCoord (x,y) = (width*(fx+0.5),height*(fy+0.5))
                   where (fx,fy) = (fromIntegral x, fromIntegral y)
hexCoord (x,y)    = (if even y then (fx+0.5)*width else width*(fx+1),if even y then height/2+(height+hexSide)/2*fy else height+hexSide/2+(height+hexSide)/2*(fy-1))
                   where (fx,fy) = (fromIntegral x, fromIntegral y)

instance Drawable Cursor where
   draw (HCursor c) = G.Translate xnew ynew cursor
                  where (xnew,ynew) = hexCoord c
   draw (SCursor c) = G.Translate xnew ynew cursor
                  where (xnew,ynew) = squareCoord c

-- constant for cursor image
cursor :: G.Picture
cursor = G.circleSolid 10

instance (Drawable a) => Drawable (WayoutGrid a) where
   draw grid = G.Pictures $ map draw $ tiles grid

instance (Drawable a, Dimensionable a) => Drawable (Game a) where
   draw (Game grid score c) = G.Translate ((-xmax-1)*width/2) ((-ymax-1)*height/2) $ G.Pictures [scoreTile,draw grid,draw c]
                             where scoreTile   = G.Translate xnew (-40) $ G.Scale 0.3 0.3 $ G.Text $ show score
                                   count       = fromIntegral $ length $ show score
                                   xnew        = -7.5*(count+1)+(xmax+1)/2*width
                                   (xmax,ymax) = getDim grid

class Grid g where
   adjacent  :: g t -> Coord -> [Coord]
   get       :: (Positionable t) => g t -> Coord -> Maybe t
   transform :: g t -> (t -> Bool) -> (t -> t) -> g t

instance Grid WayoutGrid where
   adjacent (SGrid tiles) (x,y) = [(x+1,y),(x-1,y),(x,y+1),(x,y-1)]
   adjacent (HGrid tiles) (x,y) = let z = if even y then 0 else 1
                                  in [(x+1,y),(x-1,y),(x-1+z,y+1),(x+z,y+1),(x-1+z,y-1),(x+z,y-1)]
   get grid c                   = let res = filter ((c==) . getPos) $ tiles grid
                                  in if null res then Nothing else Just (head res)
   transform grid boolf f       = fmap (\tile -> if boolf tile then f tile else tile) grid

instance Foldable WayoutGrid where
   foldr f acc grid = foldr f acc $ tiles grid

instance Functor WayoutGrid where
   fmap f (SGrid tiles) = SGrid $ fmap f tiles
   fmap f (HGrid tiles) = HGrid $ fmap f tiles

