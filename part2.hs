module Main where

import Data.Char (isSpace)
import Data.List (intercalate)
import Person

filePath :: FilePath
filePath = "person_part2.txt"

trim :: String -> String
trim = f . f
  where f = reverse . dropWhile isSpace

serializePerson :: Person -> String
serializePerson p = intercalate "\n"
    [ "name = "   ++ show (name p) 
    , "age = "    ++ show (age p)
    , "weight = " ++ show (weight p)
    ]

parseLine :: String -> Either String (String, String)
parseLine line =
    case break (== '=') line of
        (key, '=' : val) -> Right (trim key, trim val)
        _                -> Left $ "Некорректный формат строки: " ++ line

parsePerson :: String -> Either String Person
parsePerson content = do
    let nonEmptyLines = filter (not . null . trim) (lines content)
    pairs <- mapM parseLine nonEmptyLines

    rawName   <- maybe (Left "Отсутствует поле name")   Right (lookup "name" pairs)
    rawAge    <- maybe (Left "Отсутствует поле age")    Right (lookup "age" pairs)
    rawWeight <- maybe (Left "Отсутствует поле weight") Right (lookup "weight" pairs)

    Right Person
        { name   = read rawName
        , age    = read rawAge
        , weight = read rawWeight
        }

main :: IO ()
main = do
    writeFile filePath (serializePerson p1)
    putStrLn $ "Данные записаны в файл: " ++ filePath

    let shuffledContent = unlines
            [ "weight = 20.5"
            , "name = \"Winnie the Pooh\""
            , "age = 7"
            ]
    writeFile filePath shuffledContent
    putStrLn "Файл перезаписан с произвольным порядком строк."

    content <- readFile filePath
    case parsePerson content of
        Left err -> putStrLn $ "Ошибка чтения: " ++ err
        Right p2 -> do
            putStrLn "Успешно прочитан объект p2:"
            print p2
            putStrLn $ "p1 == p2: " ++ show (p1 == p2)