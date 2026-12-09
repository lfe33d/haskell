module Main where

import Person

filePath :: FilePath
filePath = "person_part1.txt"

main :: IO ()
main = do
    writeFile filePath (show p1)
    putStrLn $ "Данные записаны в файл: " ++ filePath

    content <- readFile filePath
    let p2 :: Person
        p2 = read content

    putStrLn "Прочитанный объект p2:"
    print p2
    
    putStrLn $ "p1 == p2: " ++ show (p1 == p2)