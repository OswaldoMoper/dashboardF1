-- | Las columnas de las tres tablas con «Columnas ▾» (Live Timing, Pilotos y
-- Constructores) y cuáles se pueden cerrar desde él. Cada tabla es una instancia de
-- 'TableColumn': sus columnas de fábrica, las fijas (delante, fuera del menú y sin
-- cerrarse) y las que cuentan para «siempre queda al menos una abierta»; las demás se
-- cierran sin condición. Live Timing (2026-10-02): «Pos» y «Driver» fijas, y de Gap,
-- Interval, Last Lap, Best Lap y Estado siempre queda una. Pilotos: «Pos» y «Clave» fijas,
-- y de Puntos y Victorias siempre queda una. Constructores: «Pos» y «Constructor» fijas, y
-- de Puntos y Victorias siempre queda una. Puro; quien pinta es 'Widgets.Columns'.
module Common.Columns
  ( TableColumn (..)
  , LiveColumn (..)
  , DriverColumn (..)
  , ConstructorColumn (..)
  , columnsInOrder
  , liveColumnsInOrder
  , liveColumnLabel
  , liveColumnClass
  , menuColumns
  , canClose
  , toggleColumn
  , shownColumns
  , moveTo
  , stepUp
  , stepDown
  , liveColumnKey
  , columnsFromSaved
  , menuToSaved
  , menuFromSaved
  , liveColumnsToSaved
  , liveColumnsFromSaved
  , SectorColour (..)
  , sectorCell
  , sectorClass
  ) where

import           Data.List    (nub)
import           Data.Set     (Set)
import qualified Data.Set     as Set
import           Data.Text    (Text)
import qualified Data.Text    as T

import           Common.Types (SectorMark (..))

-- | Una tabla con «Columnas ▾». Sus columnas de fábrica van de 'minBound' a 'maxBound';
-- 'fixedColumns' van delante, en su orden, no salen en el menú ni se cierran, y de
-- 'oneOpen' siempre queda al menos una abierta.
class (Ord c, Enum c, Bounded c) => TableColumn c where
  -- | La cabecera de la columna.
  columnLabel  :: c -> Text
  -- | El nombre con el que se guarda; no cambia aunque cambie la cabecera.
  columnKey    :: c -> Text
  -- | La clase de sus celdas: la hoja las estila por clase y no por posición, porque
  -- cerrar o mover una columna movería las posiciones.
  columnClass  :: c -> Text
  fixedColumns :: [c]
  oneOpen      :: [c]

instance TableColumn LiveColumn where
  columnLabel  = liveColumnLabel
  columnKey    = liveColumnKey
  columnClass  = liveColumnClass
  fixedColumns = [ColPos, ColDriver]
  oneOpen      = [ColGap, ColInterval, ColLastLap, ColBestLap, ColState]

-- | Una columna de la clasificación de pilotos.
data DriverColumn = DriverPos | DriverCode | DriverName | DriverPoints | DriverWins
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance TableColumn DriverColumn where
  columnLabel DriverPos    = "Pos"
  columnLabel DriverCode   = "Clave"
  columnLabel DriverName   = "Piloto"
  columnLabel DriverPoints = "Puntos"
  columnLabel DriverWins   = "Victorias"
  columnKey DriverPos    = "pos"
  columnKey DriverCode   = "code"
  columnKey DriverName   = "name"
  columnKey DriverPoints = "points"
  columnKey DriverWins   = "wins"
  columnClass DriverPos    = "historical__pos"
  columnClass DriverCode   = "historical__code"
  columnClass DriverName   = "historical__name"
  columnClass DriverPoints = "historical__points"
  columnClass DriverWins   = "historical__wins"
  fixedColumns = [DriverPos, DriverCode]
  oneOpen      = [DriverPoints, DriverWins]

-- | Una columna de la clasificación de constructores.
data ConstructorColumn = ConstructorPos | ConstructorName | ConstructorPoints | ConstructorWins
  deriving stock (Eq, Ord, Show, Enum, Bounded)

instance TableColumn ConstructorColumn where
  columnLabel ConstructorPos    = "Pos"
  columnLabel ConstructorName   = "Constructor"
  columnLabel ConstructorPoints = "Puntos"
  columnLabel ConstructorWins   = "Victorias"
  columnKey ConstructorPos    = "pos"
  columnKey ConstructorName   = "name"
  columnKey ConstructorPoints = "points"
  columnKey ConstructorWins   = "wins"
  columnClass ConstructorPos    = "historical__pos"
  columnClass ConstructorName   = "historical__name"
  columnClass ConstructorPoints = "historical__points"
  columnClass ConstructorWins   = "historical__wins"
  fixedColumns = [ConstructorPos, ConstructorName]
  oneOpen      = [ConstructorPoints, ConstructorWins]

-- | Las columnas de una tabla en su orden de fábrica.
columnsInOrder :: TableColumn c => [c]
columnsInOrder = [minBound .. maxBound]

-- | Una columna de Live Timing.
data LiveColumn
  = ColPos | ColDriver | ColTeam | ColGap | ColInterval | ColLastLap | ColBestLap
  | ColS1 | ColS2 | ColS3 | ColState
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Las columnas de Live Timing en el orden de la tabla.
liveColumnsInOrder :: [LiveColumn]
liveColumnsInOrder = columnsInOrder

-- | La cabecera de cada columna.
liveColumnLabel :: LiveColumn -> Text
liveColumnLabel ColPos      = "Pos"
liveColumnLabel ColDriver   = "Driver"
liveColumnLabel ColTeam     = "Team"
liveColumnLabel ColGap      = "Gap"
liveColumnLabel ColInterval = "Interval"
liveColumnLabel ColLastLap  = "Last Lap"
liveColumnLabel ColBestLap  = "Best Lap"
liveColumnLabel ColS1       = "S1"
liveColumnLabel ColS2       = "S2"
liveColumnLabel ColS3       = "S3"
liveColumnLabel ColState    = "Estado"

-- | La clase de las celdas de cada columna: la hoja las estila por clase y no por
-- posición, porque cerrar una columna movería las posiciones.
liveColumnClass :: LiveColumn -> Text
liveColumnClass ColPos      = "live-timing__pos"
liveColumnClass ColDriver   = "live-timing__driver"
liveColumnClass ColTeam     = "live-timing__team"
liveColumnClass ColGap      = "live-timing__gap"
liveColumnClass ColInterval = "live-timing__interval"
liveColumnClass ColLastLap  = "live-timing__last"
liveColumnClass ColBestLap  = "live-timing__best"
liveColumnClass ColS1       = "live-timing__sector"
liveColumnClass ColS2       = "live-timing__sector"
liveColumnClass ColS3       = "live-timing__sector"
liveColumnClass ColState    = "live-timing__state"

-- | Las columnas que salen en «Columnas ▾»: todas menos las fijas, en el orden de fábrica.
menuColumns :: TableColumn c => [c]
menuColumns = filter (`notElem` fixedColumns) columnsInOrder

-- | Si una columna abierta se puede cerrar con las cerradas que hay: no si es fija, ni
-- si es la última abierta de 'oneOpen'.
canClose :: TableColumn c => Set c -> c -> Bool
canClose closed c
  | c `notElem` menuColumns = False
  | c `elem` oneOpen        = any (\o -> o /= c && Set.notMember o closed) oneOpen
  | otherwise               = True

-- | Abre (con 'True') o cierra una columna; cerrar lo que 'canClose' no deja no
-- cambia nada.
toggleColumn :: TableColumn c => c -> Bool -> Set c -> Set c
toggleColumn c True closed = Set.delete c closed
toggleColumn c False closed
  | canClose closed c = Set.insert c closed
  | otherwise         = closed

-- | Las columnas que se pintan: las fijas delante, después las del orden dado (el del
-- menú) sin las cerradas.
shownColumns :: TableColumn c => [c] -> Set c -> [c]
shownColumns order closed =
  fixedColumns ++ filter (`Set.notMember` closed) order

-- | Lleva un elemento a la posición dada (0 es la primera); fuera de rango, al borde.
-- Si el elemento no está, la lista no cambia.
moveTo :: Eq a => a -> Int -> [a] -> [a]
moveTo x i xs
  | x `notElem` xs = xs
  | otherwise      = let rest = filter (/= x) xs
                         k    = max 0 (min (length rest) i)
                         (a, b) = splitAt k rest
                      in a ++ [x] ++ b

-- | Sube un elemento una posición; el primero no sube.
stepUp :: Eq a => a -> [a] -> [a]
stepUp x xs = case break (== x) xs of
  (a@(_ : _), _ : b) -> init a ++ [x, last a] ++ b
  _                  -> xs

-- | Baja un elemento una posición; el último no baja.
stepDown :: Eq a => a -> [a] -> [a]
stepDown x xs = case break (== x) xs of
  (a, _ : y : b) -> a ++ [y, x] ++ b
  _              -> xs

-- | El nombre con el que se guarda cada columna; no cambia aunque cambie la cabecera.
liveColumnKey :: LiveColumn -> Text
liveColumnKey ColPos      = "pos"
liveColumnKey ColDriver   = "driver"
liveColumnKey ColTeam     = "team"
liveColumnKey ColGap      = "gap"
liveColumnKey ColInterval = "interval"
liveColumnKey ColLastLap  = "last"
liveColumnKey ColBestLap  = "best"
liveColumnKey ColS1       = "s1"
liveColumnKey ColS2       = "s2"
liveColumnKey ColS3       = "s3"
liveColumnKey ColState    = "state"

-- | El orden y las cerradas guardados, por nombre, leídos contra las columnas de fábrica
-- en su orden: los nombres que no son de ninguna se ignoran (y los repetidos cuentan una
-- vez); una de fábrica que falta en el orden guardado entra justo detrás de su vecina
-- anterior de fábrica, o delante si no tiene, en el orden de fábrica. Las cerradas salen
-- por nombre, en el orden guardado, sin aplicar ninguna regla de cuáles se pueden cerrar.
columnsFromSaved :: Eq a => [a] -> (a -> Text) -> ([Text], [Text]) -> ([a], [Text])
columnsFromSaved factory key (order, closed) = (foldl place kept missing, known closed)
  where
    known      = nub . filter (`elem` map key factory)
    kept       = [c | k <- known order, c <- take 1 (filter ((== k) . key) factory)]
    missing    = [(prev, c) | (prev, c) <- zip (Nothing : map Just factory) factory, c `notElem` kept]
    place cs (Nothing, c) = c : cs
    place cs (Just p, c)  = let (a, b) = break (== p) cs in a ++ take 1 b ++ [c] ++ drop 1 b

-- | Las columnas de «Columnas ▾» como se guardan: el orden y las cerradas por nombre
-- ('columnKey'), las cerradas en el orden de fábrica. 'Nothing' si son las de fábrica:
-- todas en su orden y ninguna cerrada.
menuToSaved :: TableColumn c => ([c], Set c) -> Maybe ([Text], [Text])
menuToSaved (order, closed)
  | order == menuColumns && Set.null closed = Nothing
  | otherwise = Just (map columnKey order, map columnKey (Set.toList closed))

-- | Las columnas de «Columnas ▾» desde lo guardado ('columnsFromSaved' sobre
-- 'menuColumns'); 'Nothing', las de fábrica. Las cerradas se cierran una a una con
-- 'toggleColumn', así que la que dejaría sin ninguna de las que cuentan queda abierta.
menuFromSaved :: TableColumn c => Maybe ([Text], [Text]) -> ([c], Set c)
menuFromSaved Nothing = (menuColumns, Set.empty)
menuFromSaved (Just saved) =
  (order, foldl (flip (`toggleColumn` False)) Set.empty
            [c | k <- closed, c <- take 1 (filter ((== k) . columnKey) menuColumns)])
  where
    (order, closed) = columnsFromSaved menuColumns columnKey saved

-- | 'menuToSaved' de Live Timing.
liveColumnsToSaved :: ([LiveColumn], Set LiveColumn) -> Maybe ([Text], [Text])
liveColumnsToSaved = menuToSaved

-- | 'menuFromSaved' de Live Timing.
liveColumnsFromSaved :: Maybe ([Text], [Text]) -> ([LiveColumn], Set LiveColumn)
liveColumnsFromSaved = menuFromSaved

-- | El color de un sector: mejor de la sesión, mejor del piloto o sin marca.
data SectorColour = SectorOverall | SectorPersonal | SectorPlain
  deriving stock (Eq, Show)

-- | El texto de un sector y su color. Sin valor se enseña el previo, sin color;
-- sin ninguno de los dos, «-».
sectorCell :: SectorMark -> (Text, Maybe SectorColour)
sectorCell m
  | not (T.null (smValue m)) = (smValue m, Just c)
  | not (T.null (smPrevious m)) = (smPrevious m, Nothing)
  | otherwise = ("-", Nothing)
  where
    c | smOverall m = SectorOverall
      | smPersonal m = SectorPersonal
      | otherwise = SectorPlain

-- | La clase CSS de un sector; vacía sin color.
sectorClass :: Maybe SectorColour -> Text
sectorClass (Just SectorOverall)  = "live-timing__sector--fastest"
sectorClass (Just SectorPersonal) = "live-timing__sector--personal"
sectorClass (Just SectorPlain)    = "live-timing__sector--plain"
sectorClass Nothing               = ""
