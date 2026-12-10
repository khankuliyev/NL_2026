import qualified Data.Set as Set
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

type Cell = (Int, Int)
type Edge = (Cell, Cell)
type Maze = Set.Set Edge

type Seed = Integer

edge :: Cell -> Cell -> Edge
edge a b = if a < b then (a, b) else (b, a)

neighbors :: Int -> Int -> Cell -> [Cell]
neighbors w h (x, y) =
  filter (\(a, b) -> a >= 0 && a < w && b >= 0 && b < h)
    [(x, y-1), (x+1, y), (x, y+1), (x-1, y)]

-- Рекурсивный поиск в глубину удаляет стены между клетками.
generate :: Int -> Int -> Seed -> Maze
generate w h seed = let (_, walls, _) = visit (0, 0) Set.empty Set.empty seed
                    in walls
  where
    visit cell seen passages s = step (Set.insert cell seen) passages s
      where
        step visited paths n =
          case filter (`Set.notMember` visited) (neighbors w h cell) of
            [] -> (visited, paths, n)
            choices ->
              let nextSeed = (1103515245 * n + 12345) `mod` 2147483648
                  next = choices !! fromInteger (nextSeed `mod` toInteger (length choices))
                  (seen', paths', seed') = visit next visited
                    (Set.insert (edge cell next) paths) nextSeed
              in step seen' paths' seed'

-- Ищем выход отдельно, возвращаясь из тупиков.
solve :: Int -> Int -> Maze -> (Maybe [Cell], Int)
solve w h maze = let (path, seen) = search (0, 0) Set.empty
                 in (path, Set.size seen)
  where
    search cell seen
      | cell == (w-1, h-1) = (Just [cell], Set.insert cell seen)
      | otherwise = try (neighbors w h cell) (Set.insert cell seen)
      where
        try [] visited = (Nothing, visited)
        try (next:rest) visited
          | Set.member next visited || Set.notMember (edge cell next) maze =
              try rest visited
          | otherwise = case search next visited of
              (Just path, visited') -> (Just (cell:path), visited')
              (Nothing, visited') -> try rest visited'

render :: Int -> Int -> Maze -> [Cell] -> String
render w h maze path = unlines (top : concatMap row [0..h-1])
  where
    route = Set.fromList path
    open a b = Set.member (edge a b) maze
    top = "+   " ++ concat (replicate (w-1) "+---") ++ "+"
    row y = ["|" ++ concatMap (inside y) [0..w-1],
             "+" ++ concatMap (bottom y) [0..w-1]]
    inside y x = (if Set.member (x, y) route then " * " else "   ") ++
      if x < w-1 && open (x, y) (x+1, y) then " " else "|"
    bottom y x = (if (y == h-1 && x == w-1) ||
      (y < h-1 && open (x, y) (x, y+1)) then "   " else "---") ++ "+"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b, c] | Just w <- readMaybe a, Just h <- readMaybe b,
                Just seed <- readMaybe c, w > 0, h > 0 -> do
      let maze = generate w h seed
          (result, visited) = solve w h maze
      case result of
        Nothing -> die "Путь не найден"
        Just path -> do
          putStr (render w h maze path)
          putStrLn ("Длина пути: " ++ show (length path - 1))
          putStrLn ("Посещено клеток: " ++ show visited)
    _ -> die "Использование: runghc maze.hs <ширина> <высота> <зерно>"
