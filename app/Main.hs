
module Main (main) where


import Lib
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game

type Coord = (Int, Int)

data Dir = U | D | L | R
	deriving (Eq, Enum, Bounded)



oppDir :: Dir -> Dir
oppDir d =
	case d of
		U->D
		D->U
		L->R
		R->L


data Player =
	Player {
		pos :: Coord,
		dir :: Dir,
		prevDir :: Dir
	}

data World =
	World {
		grid :: [Coord],
		p1 :: Player,
		p2 :: Player,
		width :: Int,
		height :: Int
	}

cell::Float
cell = 5.0

initWorld :: (Int, Int) -> World
initWorld (x, y) =
	World {
		grid = [],
		p1 = Player {
			pos=(x-1,y-1),
			dir=D,
			prevDir=D
		},
		p2 = Player {
			pos=(1,1),
			dir=U,
			prevDir=U
		},
		width = x,
		height = y
	}

start = initWorld (40,40)

isGameOver :: World -> (Bool, Maybe Bool)
isGameOver w =
	elem (pos (p1 w)) (grid w) ||
	elem (pos (p2 w)) (grid w) ||
	ob (pos (p1 w)) ||
	ob (pos (p2 w)) -- HERE

toCoord :: Coord -> (Float, Float)
toCoord (x,y) = (fromIntegral x * cell, fromIntegral y * cell)

rect = rectangleSolid cell cell

utranslate = uncurry translate . toCoord

walls :: Int -> Int -> [Picture]
walls h w =
	[utranslate (s,x) $ color black $ rect | s <- [-1..w+1], x <- [-1, h+1]] ++
	[utranslate (x,s) $ color black $ rect | x<-[-1, w+1], s <- [0..h]]

renderWorld :: World -> Picture
renderWorld w = Pictures $
	[utranslate s $ color red $ rect | s<-grid w] ++
	[utranslate (pos (p1 w)) $ color green $ rect]++
	[utranslate (pos (p2 w)) $ color black $ rect ]++
	walls (height w) (width w)


changeDir :: Player -> Dir -> Player
changeDir p d =
		if d == oppDir (prevDir p) then p
		else Player {
			pos = pos p,
			dir = d,
			prevDir = prevDir p
		}


updateSnake :: Int -> Dir -> World -> World
updateSnake p d w =
	case p of
		1 -> World {
			grid = grid w,
			p1 = changeDir (p1 w) d,
			p2 = p2 w,
			width = width w,
			height = height w
		}
		2 -> World {
			grid = grid w,
			p1 = p1 w,
			p2 = changeDir (p2 w) d,
			width = width w,
			height = height w
		}




inputHandler :: Event -> World -> World
inputHandler evt world =
	case evt of
		EventKey(SpecialKey KeyUp) 	Down _ _ -> updateSnake 1 U world
		EventKey(SpecialKey KeyDown) 	Down _ _ -> updateSnake 1 D world
		EventKey(SpecialKey KeyLeft) 	Down _ _ -> updateSnake 1 L world
		EventKey(SpecialKey KeyRight) 	Down _ _ -> updateSnake 1 R world
		EventKey(Char 'w')		Down _ _ -> updateSnake 2 U world
		EventKey(Char 's')		Down _ _ -> updateSnake 2 D world
		EventKey(Char 'a')		Down _ _ -> updateSnake 2 L world
		EventKey(Char 'd')		Down _ _ -> updateSnake 2 R world
		otherwise -> world



fromDir :: Dir -> (Int, Int)
fromDir d = case d of
		U -> (0,1)
		D -> (0,-1)
		L -> (-1, 0)
		R -> (1, 0)

move :: Player -> Player
move p =
	Player {
		pos = addPos (fromDir (dir p)) (pos p),
		dir = dir p,
		prevDir = dir p
	}
	where addPos (a,b) (c,d) = (a+c,b+d)


updateWorld :: Float -> World -> World
updateWorld _ w = World {
		grid = (pos (p1 w)) : (pos (p2 w)) : grid w,
		p1 = move (p1 w),
		p2 = move (p2 w),
		width = width w,
		height = height w
	}


main :: IO ()
main = play
	(InWindow "Snake Game" (800, 600) (100, 100))
	white
	3
	start
	renderWorld
	inputHandler
	updateWorld
