import System.IO

type Point = ([Double], Int)
type Distance = (Int, Int, Double)

readInputFile :: String -> IO [Point]
readInputFile filePath = do
    content <- readFile filePath
    let linesContent = lines content
    let points = zipWith parseLine linesContent [1..]
    return points
  where
    parseLine line index = (parseCoords line, index)
    parseCoords line = map read (splitOn ',' line)

-- divide string
splitOn :: Char -> String -> [String]
splitOn _ [] = []
splitOn delimiter str = 
    let (before, remainder) = break (== delimiter) str
    in before : case remainder of
                    [] -> []
                    (_:after) -> splitOn delimiter after

writeOutputFile :: String -> [[Int]] -> IO ()
writeOutputFile filePath groups = do
    handle <- openFile filePath WriteMode
    mapM_ (writeGroup handle) groups
    hClose handle
  where
    writeGroup handle group = do
        let groupStr = intercalate "," (map show group)
        hPutStrLn handle groupStr

intercalate :: String -> [String] -> String
intercalate _ [] = ""
intercalate _ [x] = x
intercalate sep (x:xs) = x ++ sep ++ intercalate sep xs

calculateDistance :: [Double] -> [Double] -> Double
calculateDistance point1 point2 = sqrt $ sum $ zipWith (\x y -> (x - y) ** 2) point1 point2
 
buildDistancesList :: [Point] -> [Distance]
buildDistancesList inputData = go (head inputData) [snd (head inputData)] []
  where
    go currentPoint visitedPoints distances
        | length visitedPoints >= length inputData = distances
        | otherwise = 
            let unvisited = filter (\(_, idx) -> not (elem idx visitedPoints)) inputData 
                (nextPoint, minDist) = findNearestPoint (fst currentPoint) unvisited
                newVisited = visitedPoints ++ [snd nextPoint]
                newDistance = (snd currentPoint, snd nextPoint, minDist)
            in go nextPoint newVisited (distances ++ [newDistance])
    
    findNearestPoint currentCoords candidates =
        let withDistances = map (\p@(coords, idx) -> (p, calculateDistance currentCoords coords)) candidates
            nearest = minimumByDistance withDistances
        in (fst nearest, snd nearest)
    
    minimumByDistance [x] = x
    minimumByDistance (x:xs) = 
        let best = minimumByDistance xs
        in if snd x < snd best || (snd x == snd best && snd (fst x) < snd (fst best))
           then x else best

sortDistances :: [Distance] -> [Distance]
sortDistances [] = []
sortDistances (x:xs) = 
    let smaller = [y | y <- xs, compareDistance y x]
        larger = [y | y <- xs, not (compareDistance y x)]
    in sortDistances larger ++ [x] ++ sortDistances smaller
  where
    compareDistance (p1_1, p1_2, d1) (p2_1, p2_2, d2)
        | d1 > d2 = True
        | d1 < d2 = False
        | otherwise = p1_1 < p2_1 

-- remove os últimos k-1 elementos da lista
takeK :: Int -> [a] -> [a]
takeK n xs = take (length xs - n) xs

-- gera a lista de grupos
findGroups :: [Distance] -> Int -> [Point] -> [[Int]]
findGroups distances k inputData =
    let sortedDistances = sortDistances distances
        remainingEdges = takeK (k - 1) sortedDistances
        allNodes = map snd inputData
        components = findConnectedPoints allNodes remainingEdges
    in components

findConnectedPoints :: [Int] -> [Distance] -> [[Int]]
findConnectedPoints nodes edges = go nodes []
  where
    go [] components = components -- quando nao há mais nós a serem processados retorna a lista de listas de componente
    go (node:restNodes) components =
        if any (elem node) components 
        then go restNodes components -- se o nó atual ja pertence a alguma lista (grupo) pula pro restante
        else let component = dfs node [] -- se não realiza busca em profundidade para encontrar os nós conectados ao node atual
                 newRestNodes = filter (\n -> not (elem n component)) restNodes
             in go newRestNodes (component : components)
    
    dfs node visited
        | elem node visited = [] -- se ja foi visitado retorna lista vazia
        | otherwise = -- se não encontra os nós vizinhos e realiza a busca em cada vizinho não visitado
            let neighbors = findNeighbors node edges
                unvisitedNeighbors = filter (\n -> not (elem n (node:visited))) neighbors
                neighborComponents = concatMap (\n -> dfs n (node:visited)) unvisitedNeighbors
            in node : neighborComponents -- retorna o nó concatenado com seus vizinhos e os componentes dos vizinhos
    
    findNeighbors node edges = 
        concatMap (\(n1, n2, _) -> 
            if n1 == node then [n2] -- se n1 é o nó procurado, adiciona n2 como vizinho. (n1,n2,_) representa um dado do tipo Distance
            else if n2 == node then [n1] -- caso contrário ao de cima
            else []) edges

main :: IO ()
main = do
    putStr "Forneca o nome do arquivo de entrada: "
    inputFile <- getLine
    
    putStr "Forneca o nome do arquivo de saida: "
    outputFile <- getLine
    
    putStr "Forneca o numero de grupos (K): "
    kStr <- getLine
    let k = read kStr :: Int
    
    inputData <- readInputFile inputFile
    let distances = buildDistancesList inputData

    -- para debug
    -- putStrLn "Distâncias:"
    -- mapM_ print distances
    
    let groups = findGroups distances k inputData
    
    writeOutputFile outputFile groups
    
    putStrLn "Agrupamentos:"
    mapM_ (\group -> putStrLn $ intercalate ", " (map show group)) groups 