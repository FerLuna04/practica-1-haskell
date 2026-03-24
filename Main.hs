module Main where

import System.IO
import System.Directory (doesFileExist)
import Data.List (intercalate, find)

-- ============================================================
-- 1. TIPO DE DATO
-- ============================================================

data Student = Student
  { studentId   :: String
  , studentName :: String
  , entryTime   :: String        -- "HH:MM"
  , exitTime    :: Maybe String  -- Nothing = aun adentro
  } deriving (Show)


-- ============================================================
-- 2. PARSEO Y SERIALIZACION  (archivo <-> memoria)
-- ============================================================

-- Parte una cadena en trozos usando un caracter delimitador
splitOn :: Char -> String -> [String]
splitOn _ "" = [""]
splitOn delim str =
  foldr f [""] str
  where
    f c (x:xs)
      | c == delim = "" : x : xs
      | otherwise  = (c : x) : xs
    f _ [] = []

-- Convierte una linea del archivo en un Student
parseStudent :: String -> Maybe Student
parseStudent line =
  let parts = splitOn ',' line
  in if length parts < 4
       then Nothing
       else Just Student
              { studentId   = parts !! 0
              , studentName = parts !! 1
              , entryTime   = parts !! 2
              , exitTime    = let t = parts !! 3
                              in if t == "" then Nothing else Just t
              }

-- Convierte un Student en una linea para guardar en el archivo
serializeStudent :: Student -> String
serializeStudent s =
  intercalate ","
    [ studentId   s
    , studentName s
    , entryTime   s
    , case exitTime s of
        Nothing -> ""
        Just t  -> t
    ]


-- ============================================================
-- 3. MANEJO DE ARCHIVO
-- ============================================================

filePath :: FilePath
filePath = "University.txt"

-- Carga todos los estudiantes desde el archivo
loadStudents :: FilePath -> IO [Student]
loadStudents path = do
  exists <- doesFileExist path
  if not exists
    then do
      putStrLn $ "Archivo '" ++ path ++ "' no encontrado. Se iniciara con lista vacia."
      return []
    else do
      contents <- readFile path
      let ls = filter (not . null) (lines contents)
      let students = [ s | Just s <- map parseStudent ls ]
      putStrLn $ "Archivo cargado. Estudiantes registrados: " ++ show (length students)
      return students

-- Guarda la lista completa de estudiantes en el archivo
saveStudents :: FilePath -> [Student] -> IO ()
saveStudents path students = do
  let content = unlines (map serializeStudent students)
  writeFile path content


-- ============================================================
-- 4. VALIDACION DE TIEMPO
-- ============================================================

-- Verifica que el tiempo tenga formato HH:MM valido
isValidTime :: String -> Bool
isValidTime t =
  length t == 5
  && t !! 2 == ':'
  && all isDigitChar (take 2 t)
  && all isDigitChar (drop 3 t)
  && let h = read (take 2 t) :: Int
         m = read (drop 3 t) :: Int
     in h >= 0 && h <= 23 && m >= 0 && m <= 59

isDigitChar :: Char -> Bool
isDigitChar c = c >= '0' && c <= '9'

-- Convierte "HH:MM" a minutos totales desde las 00:00
timeToMinutes :: String -> Int
timeToMinutes t =
  let h = read (take 2 t) :: Int
      m = read (drop 3 t) :: Int
  in h * 60 + m

-- Convierte minutos a formato "HH:MM"
minutesToTime :: Int -> String
minutesToTime total =
  let h = total `div` 60
      m = total `mod` 60
  in pad h ++ ":" ++ pad m
  where
    pad n = if n < 10 then "0" ++ show n else show n


-- ============================================================
-- 5. FUNCIONES DEL MENU
-- ============================================================

-- ---- 5.1  CHECK IN ----------------------------------------
checkIn :: [Student] -> IO [Student]
checkIn students = do
  putStr "Ingrese el ID del estudiante: "
  hFlush stdout
  sid <- getLine
  -- Verificar si ya esta adentro (check in sin check out)
  case find (\s -> studentId s == sid && exitTime s == Nothing) students of
    Just _ -> do
      putStrLn "El estudiante ya esta dentro de la universidad."
      return students
    Nothing -> do
      putStr "Ingrese el nombre del estudiante: "
      hFlush stdout
      sname <- getLine
      t <- askTime "Ingrese la hora de entrada (HH:MM): "
      let newStudent = Student
            { studentId   = sid
            , studentName = sname
            , entryTime   = t
            , exitTime    = Nothing
            }
      let updated = students ++ [newStudent]
      saveStudents filePath updated
      putStrLn $ "Check In registrado para " ++ sname ++ " a las " ++ t ++ "."
      return updated

-- ---- 5.2  CHECK OUT ---------------------------------------
checkOut :: [Student] -> IO [Student]
checkOut students = do
  putStr "Ingrese el ID del estudiante: "
  hFlush stdout
  sid <- getLine
  case find (\s -> studentId s == sid && exitTime s == Nothing) students of
    Nothing -> do
      putStrLn "Estudiante no encontrado o ya hizo Check Out."
      return students
    Just s -> do
      t <- askTime "Ingrese la hora de salida (HH:MM): "
      -- Validar que salida sea posterior a entrada
      let entryMin = timeToMinutes (entryTime s)
          exitMin  = timeToMinutes t
      if exitMin <= entryMin
        then do
          putStrLn "La hora de salida debe ser posterior a la hora de entrada."
          return students
        else do
          let updated = map (\x ->
                if studentId x == sid && exitTime x == Nothing
                  then x { exitTime = Just t }
                  else x) students
          saveStudents filePath updated
          let diff = exitMin - entryMin
          putStrLn $ "Check Out registrado. Tiempo en la universidad: "
                     ++ show diff ++ " minutos ("
                     ++ minutesToTime diff ++ ")."
          return updated

-- ---- 5.3  BUSCAR POR ID -----------------------------------
searchById :: [Student] -> IO ()
searchById students = do
  putStr "Ingrese el ID a buscar: "
  hFlush stdout
  sid <- getLine
  let results = filter (\s -> studentId s == sid) students
  if null results
    then putStrLn "No se encontro ningun estudiante con ese ID."
    else mapM_ printStudent results

-- ---- 5.4  LISTAR ESTUDIANTES ------------------------------
listStudents :: [Student] -> IO ()
listStudents [] = putStrLn "No hay estudiantes registrados."
listStudents students = do
  putStrLn "\n--- LISTA DE ESTUDIANTES ---"
  putStrLn $ padR 10 "ID" ++ padR 20 "Nombre" ++ padR 8 "Entrada" ++ "Salida"
  putStrLn (replicate 50 '-')
  mapM_ printStudentRow students
  putStrLn $ "\nTotal: " ++ show (length students) ++ " registro(s)."

-- ---- 5.5  CALCULAR TIEMPO ---------------------------------
calcTime :: [Student] -> IO ()
calcTime students = do
  putStr "Ingrese el ID del estudiante: "
  hFlush stdout
  sid <- getLine
  let results = filter (\s -> studentId s == sid && exitTime s /= Nothing) students
  if null results
    then putStrLn "No se encontro un registro completo (con salida) para ese ID."
    else mapM_ printDuration results

-- ============================================================
-- 6. HELPERS DE PRESENTACION
-- ============================================================

padR :: Int -> String -> String
padR n s = take n (s ++ repeat ' ')

printStudent :: Student -> IO ()
printStudent s = do
  putStrLn $ "\n  ID      : " ++ studentId s
  putStrLn $ "  Nombre  : " ++ studentName s
  putStrLn $ "  Entrada : " ++ entryTime s
  putStrLn $ "  Salida  : " ++ maybe "Aun dentro" id (exitTime s)

printStudentRow :: Student -> IO ()
printStudentRow s =
  putStrLn $ padR 10 (studentId s)
           ++ padR 20 (studentName s)
           ++ padR 8  (entryTime s)
           ++ maybe "---" id (exitTime s)

printDuration :: Student -> IO ()
printDuration s =
  case exitTime s of
    Nothing -> putStrLn $ studentName s ++ " aun esta dentro."
    Just t  ->
      let diff = timeToMinutes t - timeToMinutes (entryTime s)
      in putStrLn $ studentName s
                 ++ " estuvo " ++ show diff ++ " minutos ("
                 ++ minutesToTime diff ++ ") en la universidad."

-- Pide una hora al usuario y la valida
askTime :: String -> IO String
askTime prompt = do
  putStr prompt
  hFlush stdout
  t <- getLine
  if isValidTime t
    then return t
    else do
      putStrLn "Formato invalido. Use HH:MM (ejemplo: 09:05)."
      askTime prompt


-- ============================================================
-- 7. MENU PRINCIPAL
-- ============================================================

showMenu :: IO ()
showMenu = do
  putStrLn "\n======================================"
  putStrLn "   SISTEMA DE REGISTRO UNIVERSITARIO"
  putStrLn "======================================"
  putStrLn "  1. Check In"
  putStrLn "  2. Check Out"
  putStrLn "  3. Buscar por ID"
  putStrLn "  4. Listar estudiantes"
  putStrLn "  5. Calcular tiempo de permanencia"
  putStrLn "  6. Salir"
  putStrLn "======================================"
  putStr   "  Opcion: "
  hFlush stdout

menuLoop :: [Student] -> IO ()
menuLoop students = do
  showMenu
  option <- getLine
  case option of
    "1" -> checkIn     students >>= menuLoop
    "2" -> checkOut    students >>= menuLoop
    "3" -> searchById  students  >> menuLoop students
    "4" -> listStudents students  >> menuLoop students
    "5" -> calcTime    students  >> menuLoop students
    "6" -> putStrLn "Hasta luego."
    _   -> putStrLn "Opcion invalida. Intente de nuevo." >> menuLoop students


-- ============================================================
-- 8. PUNTO DE ENTRADA
-- ============================================================

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  students <- loadStudents filePath
  menuLoop students