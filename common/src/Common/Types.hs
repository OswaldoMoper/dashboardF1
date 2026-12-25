-- | Tipos compartidos del dominio del F1 Functional Dashboard.

module Common.Types where

import           Common.Format (ClockForm (..), formatClock, formatCountdown)
import           Data.Aeson    (FromJSON (..), ToJSON (..), object, withObject,
                                withText, (.!=), (.:), (.:?), (.=))
import           Data.Maybe    (catMaybes, fromMaybe, isJust, listToMaybe)
import           Data.Text     (Text)
import qualified Data.Text     as T
import           GHC.Generics  (Generic)

-- | Identificador de un widget dentro de un 'Layout'.
newtype WidgetId = WidgetId Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Identificador de un 'CardGroup' dentro de un 'Layout'.
newtype GroupId = GroupId Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Identificador de un 'Layout'.
newtype LayoutId = LayoutId Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Estado de un piloto en la clasificación de una sesión.
--
-- Es __campo propio y no la ausencia de otro dato__, y eso lo decidió una
-- medición: en la sesión 11353, de los 6 pilotos con @dnf: true@ hay __uno__
-- (coche 23) que sí trae @position@. Estado y posición son hechos
-- independientes, así que un @'Maybe' Int@ en 'ltPosition' no podría
-- expresarlos —y además obligaría a decidir dónde ordenar los 'Nothing'—.
-- Decidido el 2026-08-27.
--
-- 'Running' es el estado por defecto: significa «no consta que abandonara», no
-- «se comprobó que sigue en pista». Es lo que se sirve cuando
-- @\/session_result@ no contesta o no menciona al piloto.
data DriverStatus
  = Running        -- ^ En carrera o clasificado sin incidencia.
  | Dnf            -- ^ Abandonó (/did not finish/).
  | Dns            -- ^ No tomó la salida (/did not start/).
  | Dsq            -- ^ Descalificado.
  deriving stock (Eq, Show, Generic)

-- Los cuatro constructores son nularios, así que el @allNullaryToStringTag@ de
-- aeson serializa esto como cadena (@\"Dnf\"@) y no como objeto etiquetado.
instance ToJSON DriverStatus
instance FromJSON DriverStatus

-- | Etiqueta de presentación de un 'DriverStatus'.
--
-- Vive aquí y no en el widget por el criterio de 'Common.Format'
-- (2026-08-26): la lógica pura del cliente se muda a
-- @common@ para ser __testeable__, porque el paquete @frontend@ no tiene suite.
-- No va en 'Common.Format', que es formateo
-- de cifras y aquella decisión se negó a convertirlo en cajón de sastre.
--
-- 'Running' da cadena vacía y no la raya de 'Common.Format.noData': la raya
-- significa «nadie dio esta cifra», y aquí sí se sabe el estado — es que no hay
-- nada que señalar. La celda queda en blanco a propósito, para que las tres
-- marcas destaquen.
statusLabel :: DriverStatus -> Text
statusLabel Running = ""
statusLabel Dnf     = "DNF"
statusLabel Dns     = "DNS"
statusLabel Dsq     = "DSQ"

-- | Fila del widget de live timing.
data LiveTimingRow = LiveTimingRow
  { ltPosition        :: Int
  , ltCar             :: Text  -- ^ Número de coche (p. ej. @"16"@), o vacío si la fuente no lo dio.
  , ltDriver          :: Text
  , ltTeam            :: Text
  , ltGap             :: Text  -- ^ Gap al líder (p. ej. @"+1.234"@ o @"LEADER"@).
  , ltInterval        :: Text  -- ^ Intervalo al coche de delante.
  , ltLastLap         :: Text  -- ^ Última vuelta (p. ej. @"1:23.456"@).
  , ltStatus          :: DriverStatus
    -- ^ Abandono, no-salida o descalificación; 'Running' si no consta ninguna.
    -- Sin él una fila de abandono es indistinguible de una normal, y sus
    -- 'ltGap' e 'ltInterval' son los de su última muestra: el coche 3 de la
    -- 11353 sale en P22 con @"+5.672"@ habiendo hecho 0 vueltas.
  , ltBestLap         :: Text  -- ^ Mejor vuelta de la sesión, o @"-"@.
  , ltPartBestLap     :: Text
    -- ^ Mejor vuelta en la parte en curso de una clasificación (Q1, Q2 o Q3), o
    -- @"-"@; __vacío__ si la sesión no tiene partes o la fuente no las sabe.
  , ltPartBests       :: [Text]
    -- ^ La mejor de cada parte de una clasificación, en orden, @"-"@ en la que no
    -- tiene vuelta. Vacía fuera de clasificación.
  , ltKnockedOut      :: Bool  -- ^ Eliminado en una parte anterior de la clasificación.
  , ltCutoff          :: Bool
    -- ^ Sin tiempo dentro del 107 %, también quien aún no ha marcado vuelta. __No es
    -- la zona de eliminación.__
  , ltLastSectors     :: [Text]
    -- ^ Los tres sectores de 'ltLastLap', solo si suman su tiempo; vacía si no se
    -- saben. Solo los da el feed.
  , ltBestSectors     :: [Text]
    -- ^ Los tres sectores de 'ltBestLap', vacía si no se vieron en ninguna foto
    -- (marcada antes de abrir, o antes de un reinicio del backend).
  , ltPartBestSectors :: [[Text]]
    -- ^ Los de cada una de 'ltPartBests', en su orden; vacía la de una parte sin ellos.
  , ltSectorMarks     :: [SectorMark]
    -- ^ Los tres sectores tal como los deja el feed; vacía fuera del feed.
  , ltSectorBests     :: [Text]
    -- ^ El mejor de cada sector del piloto, @"-"@ el que no tiene; vacía fuera del feed.
  }
  deriving stock (Eq, Show, Generic)

-- | Un sector de la última vuelta con su marca del feed: valor, valor previo y si es
-- el mejor de la sesión ('smOverall') o el mejor del piloto ('smPersonal').
data SectorMark = SectorMark
  { smValue    :: Text
  , smPrevious :: Text
  , smOverall  :: Bool
  , smPersonal :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SectorMark
instance FromJSON SectorMark

instance ToJSON LiveTimingRow

-- | Las claves de 'ltSectorMarks' y 'ltSectorBests' pueden faltar (vacías).
instance FromJSON LiveTimingRow where
  parseJSON = withObject "LiveTimingRow" $ \o ->
    LiveTimingRow
      <$> o .: "ltPosition"
      <*> o .: "ltCar"
      <*> o .: "ltDriver"
      <*> o .: "ltTeam"
      <*> o .: "ltGap"
      <*> o .: "ltInterval"
      <*> o .: "ltLastLap"
      <*> o .: "ltStatus"
      <*> o .: "ltBestLap"
      <*> o .: "ltPartBestLap"
      <*> o .: "ltPartBests"
      <*> o .: "ltKnockedOut"
      <*> o .: "ltCutoff"
      <*> o .: "ltLastSectors"
      <*> o .: "ltBestSectors"
      <*> o .: "ltPartBestSectors"
      <*> o .:? "ltSectorMarks" .!= []
      <*> o .:? "ltSectorBests" .!= []

-- | Una fila sin nada, de la que se parte para construir otra por nombre: posición 0,
-- 'Running', los textos vacíos, las listas vacías y las marcas apagadas.
emptyLiveRow :: LiveTimingRow
emptyLiveRow =
  LiveTimingRow
    { ltPosition        = 0
    , ltCar             = ""
    , ltDriver          = ""
    , ltTeam            = ""
    , ltGap             = ""
    , ltInterval        = ""
    , ltLastLap         = ""
    , ltStatus          = Running
    , ltBestLap         = ""
    , ltPartBestLap     = ""
    , ltPartBests       = []
    , ltKnockedOut      = False
    , ltCutoff          = False
    , ltLastSectors     = []
    , ltBestSectors     = []
    , ltPartBestSectors = []
    , ltSectorMarks     = []
    , ltSectorBests     = []
    }

-- | Qué vueltas rápidas se marcan en cada fila, en el orden de entrada: la más rápida
-- de la sesión (en negrita) y la más rápida de la parte en curso (en morado). Sin
-- partes —ninguna fila trae 'ltPartBestLap'— la parte es la sesión entera, y las dos
-- marcas van juntas (2026-10-02). Un empate marca a todos los empatados.
bestLapMarks :: [LiveTimingRow] -> [(Bool, Bool)]
bestLapMarks rows = zip (marks ltBestLap) (if hasParts then marks ltPartBestLap else marks ltBestLap)
  where
    hasParts = any (not . T.null . ltPartBestLap) rows
    marks field =
      let times = map (lapSeconds . field) rows
          best  = minimumMaybe (catMaybes times)
       in map (\t -> isJust t && t == best) times
    minimumMaybe [] = Nothing
    minimumMaybe xs = Just (minimum xs)

-- | Una raya de la tabla de una clasificación, encima de una fila.
data RowBreak
  = BreakKnockedOut Text
    -- ^ Empiezan los eliminados de una parte; trae su texto: @fuera en Q1@.
  | BreakCut
    -- ^ La raya roja: empieza la zona de eliminación de la parte en curso.
  deriving stock (Eq, Show)

-- | Las rayas de la tabla, una por fila y en el orden de entrada; 'Nothing' donde no
-- va ninguna, y en todas fuera de clasificación.
--
-- __Quién cae lo dice la posición y no el corte del 107 %__ ('ltCutoff'): con
-- 'siEntries' @[22, 16, 10]@, la Q1 elimina desde el 17 y la Q2 desde el 11. __Los
-- eliminados son los que el feed marca__ ('ltKnockedOut'): tras la bandera el orden
-- todavía cambia, y hasta que los marca sigue la raya roja.
rowBreaks :: Maybe SessionInfo -> [LiveTimingRow] -> [Maybe RowBreak]
rowBreaks session = map (\r -> session >>= breakAbove r)
  where
    breakAbove r s = do
      part <- siPart s
      let above n = Just (ltPosition r - 1) == passingFrom s n
      if ltKnockedOut r
        then (\q -> BreakKnockedOut ("fuera en " <> partLabel s q))
               <$> listToMaybe (filter above [1 .. part - 1])
        else if above part then Just BreakCut else Nothing

-- | Cuántos pasan de la parte @q@ de una clasificación, que son los que entran en la
-- siguiente ('siEntries'); 'Nothing' si no se sabe o si @q@ es la última.
passingFrom :: SessionInfo -> Int -> Maybe Int
passingFrom s q = listToMaybe (drop q (siEntries s))

-- | En qué parte anterior a la en curso ('siPart') cae quien acaba en esa posición, por
-- la misma regla que 'rowBreaks': con 'siEntries' @[22, 16, 10]@ y la Q3 en curso, el
-- 17 cae en la Q1 y el 11 en la Q2. 'Nothing' si pasa, o sin parte o sin entradas.
knockedOutIn :: SessionInfo -> Int -> Maybe Int
knockedOutIn s pos = do
  part <- siPart s
  listToMaybe [ q | q <- [1 .. part - 1], Just n <- [passingFrom s q], pos > n ]

-- | El 107 % junto al título de Live Timing: @107 %: 1:45.800@. Solo en la Q1: en las
-- siguientes el feed sigue mandando el último.
cutOffLabel :: SessionInfo -> Maybe Text
cutOffLabel s
  | siPart s == Just 1 = ("107 %: " <>) <$> siCutOffTime s
  | otherwise          = Nothing

-- | Qué filas llevan «>107 %» en Estado, en el orden de entrada; solo en la Q1.
-- Mientras rueda, quien tiene vuelta más lenta que el corte; desde su bandera, también
-- quien no tiene ninguna.
--
-- __Tienen que decirlo los dos, el feed ('ltCutoff') y el tiempo contra el corte__:
-- el feed marca de más durante un rato (una vuelta ya dentro del corte que se enseña
-- puede seguir marcada), y lo que sabe el feed y no los tiempos no se contradice.
overCutOff :: Maybe SessionInfo -> [LiveTimingRow] -> [Bool]
overCutOff session = map over
  where
    q1 = session >>= \s -> if siPart s == Just 1 then Just s else Nothing
    flagged s = (srState <$> siState s) == Just SessionChequered
    over r = case (q1, lapSeconds =<< listToMaybe (ltPartBests r)) of
      (Just s, Just lap) -> ltCutoff r && maybe False (lap >) (lapSeconds =<< siCutOffTime s)
      (Just s, Nothing)  -> ltCutoff r && flagged s
      _                  -> False

-- | Un tiempo de vuelta en segundos: @«1:23.456»@ o @«59.876»@; 'Nothing' si no lo es
-- (la raya, vacío).
lapSeconds :: Text -> Maybe Double
lapSeconds t = case T.splitOn ":" (T.strip t) of
  [m, s] -> (+) <$> ((* 60) <$> readNum m) <*> readNum s
  [s]    -> readNum s
  _      -> Nothing
  where
    readNum x = case reads (T.unpack x) of
      [(v, "")] | v >= 0 -> Just v
      _                  -> Nothing

-- | En qué punto de su vida está una sesión.
--
-- __Los tres primeros son los únicos observados__ en las dos sesiones grabadas
-- —una clasificación y una carrera—, y salen del campo de estado del tema de
-- información de sesión del feed, no del tema de estado, que es otro y cicla por
-- segmento. Medido: el campo __nunca__ pasa por «terminada»; va de «en marcha» a
-- «finalizada» directamente, también en una clasificación con tres cortes.
--
-- __'SessionUnknown' lleva el texto dentro, y eso lo aparta de
-- 'Common.Origin.originFrom'__, que ante un valor irreconocible devuelve 'Nothing'
-- y lo tira. La asimetría es del emisor: aquellos valores los pone nuestro propio
-- backend, y éstos los pone el feed, que es de terceros y puede estrenar un estado
-- sin avisar. Conservarlo es lo que permite ver __cuál__ llegó en vez de solo saber
-- que hubo uno.
data SessionState
  = SessionInactive       -- ^ Anunciada y todavía sin empezar.
  | SessionStarted        -- ^ En marcha.
  | SessionChequered      -- ^ Bandera a cuadros: acaba de terminar una parte o la
                          -- sesión, y el resultado aún puede cambiar. El campo
                          -- del feed no la tiene: la deduce el backend de los
                          -- avisos de control de carrera.
  | SessionRedFlag        -- ^ Parada con bandera roja, hasta la verde. También la
                          -- deduce el backend de control de carrera.
  | SessionRedEnded Text  -- ^ Una parte de la clasificación que acabó en roja sin
                          -- reanudarse, con su nombre ('partName'), hasta que sale
                          -- la siguiente. También la deduce el backend.
  | SessionFinalised      -- ^ Terminada, y su resultado ya no cambia.
  | SessionUnknown Text   -- ^ Un valor que el feed emite y aquí no se reconoce.
  deriving stock (Eq, Show, Generic)

-- | El valor tal cual viaja, que para lo desconocido es lo que el feed dijo.
sessionStateLabel :: SessionState -> Text
sessionStateLabel SessionInactive     = "Inactive"
sessionStateLabel SessionStarted      = "Started"
sessionStateLabel SessionChequered    = "Chequered"
sessionStateLabel SessionRedFlag      = "Red"
sessionStateLabel (SessionRedEnded p) = redEndedPrefix <> p
sessionStateLabel SessionFinalised    = "Finalised"
sessionStateLabel (SessionUnknown t)  = t

-- | Lo que precede al nombre de la parte en el valor de 'SessionRedEnded'.
redEndedPrefix :: Text
redEndedPrefix = "RedEnded:"

-- | El estado a partir del valor del feed. __No falla:__ lo que no reconoce se
-- conserva, que es el motivo de que 'SessionUnknown' exista.
--
-- Recorta y compara en minúsculas por el criterio de 'Common.Origin.originFrom'
-- —un valor de cable atraviesa cosas que no controlamos— pero __guarda el texto sin
-- normalizar__: lo que se enseña es lo que llegó, o el aviso mentiría sobre su
-- propia causa.
sessionStateFrom :: Text -> SessionState
sessionStateFrom raw =
  case T.toLower (T.strip raw) of
    "inactive"  -> SessionInactive
    "started"   -> SessionStarted
    "chequered" -> SessionChequered
    "red"       -> SessionRedFlag
    "finalised" -> SessionFinalised
    _           -> maybe (SessionUnknown raw) SessionRedEnded (T.stripPrefix redEndedPrefix raw)

-- __Instancias a mano, y no el derive genérico del resto del módulo.__ Con un
-- constructor que lleva carga, el genérico emitiría un objeto etiquetado para todos
-- —@{"tag":"SessionStarted"}@— y el cable dejaría de parecerse a
-- 'DriverStatus', que viaja como cadena. Así viaja siempre una cadena y __la del
-- estado desconocido es la que el feed mandó__, que es justo lo que hay que poder
-- leer al otro lado.
instance ToJSON SessionState where
  toJSON = toJSON . sessionStateLabel

instance FromJSON SessionState where
  parseJSON = withText "SessionState" (pure . sessionStateFrom)

-- | Si una sesión en ese estado sigue dando directo.
--
-- __El feed no deja de contestar cuando la sesión acaba__, y eso está medido: tras
-- la bandera siguió publicando 9 min 20 s y después latió cada 15 s
-- indefinidamente, devolviendo la clasificación final como si fuera de ahora
-- (2026-09-13 (b)). O sea que «¿hay directo?» no se puede deducir de que el feed
-- conteste.
--
-- __Lo que sí deja de publicar, más tarde, son las filas__, y entonces la tabla
-- vacía basta para servir lo guardado sin este predicado. Medido a los dos lados: el
-- feed servía la clasificación final el mismo día de la carrera y el siguiente, y a
-- los dos días ya no. O sea que la ventana que este predicado cubre es la de
-- __después de la bandera y antes de que el feed se vacíe__ — que es exactamente el
-- rato en que alguien está mirando la pantalla.
--
-- __'SessionFinalised' es la única señal, y es única de verdad:__ sale exactamente
-- una vez en las dos sesiones grabadas, mientras que «terminada» cicla por segmento
-- —tres veces en una clasificación— y «empezada» con ella (2026-09-13 (c)).
--
-- __Lo que no se reconoce sigue dando directo:__ un estado nuevo del feed no es una
-- sesión acabada, y tratarlo como tal escondería la única fuente que publica durante
-- una carrera.
sessionIsLive :: SessionState -> Bool
sessionIsLive SessionFinalised = False
sessionIsLive _                = True

-- | Si consta que hay una sesión en curso ahora mismo.
--
-- __No es la negación de 'sessionIsLive', y la diferencia son los dos huecos.__
-- Aquél contesta «¿lo que el feed sirve sigue siendo el directo?» y ante la duda
-- dice que sí, porque callar escondería la única fuente que publica durante una
-- carrera. Éste contesta «¿hay carrera?» y ante la duda dice que no: __hace falta
-- que conste__, no basta con que no conste lo contrario.
--
-- De ahí que el 'Nothing' —ni sesión, ni estado dentro de ella— apague. Es el
-- criterio contrario al que aplica la escalera del feed sobre el mismo hueco, y son
-- dos preguntas distintas sobre el mismo dato.
--
-- __'SessionInactive' apaga aunque sea una sesión viva:__ el feed publica la
-- parrilla hasta cuarenta minutos antes de empezar, así que anunciada y en marcha
-- son cosas distintas y solo la segunda está pasando.
--
-- __'SessionChequered', 'SessionRedFlag' y 'SessionRedEnded' también apagan__: no rueda
-- nadie, aunque la sesión siga viva para el feed.
--
-- __Lo desconocido enciende__, compuesto de 'sessionIsLive' en vez de repetido: un
-- estado nuevo del feed llega durante una sesión, no después.
sessionInProgress :: Maybe SessionState -> Bool
sessionInProgress = maybe False inProgress
  where
    inProgress SessionInactive     = False
    inProgress SessionChequered    = False
    inProgress SessionRedFlag      = False
    inProgress (SessionRedEnded _) = False
    inProgress s                   = sessionIsLive s

-- | Si la sesión sigue en pista: en marcha ('sessionInProgress') o parada
-- ('sessionHalted'), hasta «Finalizada». Mientras, la derecha de la banda calla
-- ('NextSilent') y, con otra sesión elegida, la banda avisa del directo.
sessionRolling :: Maybe SessionState -> Bool
sessionRolling s = sessionInProgress s || maybe False sessionHalted s

-- | Si la sesión sigue viva con la pista parada: con bandera a cuadros, con la roja o con
-- una parte terminada en roja.
sessionHalted :: SessionState -> Bool
sessionHalted SessionChequered    = True
sessionHalted SessionRedFlag      = True
sessionHalted (SessionRedEnded _) = True
sessionHalted _                   = False

-- | De dónde salió un estado.
--
-- __'Derived' no es un estado peor, es un estado que nadie dijo.__ Quien lo lee
-- tiene que poder distinguirlo, porque el día que se repitan sesiones pasadas
-- todas saldrían por el mismo sitio y sin esto se perdería en silencio la
-- propiedad de que lo que viaja es lo que la fuente publicó.
--
-- Los dos constructores son nularios, así que viaja como cadena igual que
-- 'DriverStatus'.
data StateBasis
  = Heard    -- ^ La fuente publicó el estado: es literalmente lo que dijo.
  | Derived  -- ^ Nadie lo publicó; sale de la hora de fin del calendario.
  deriving stock (Eq, Show, Generic)

instance ToJSON StateBasis
instance FromJSON StateBasis

-- | El estado de una sesión y de dónde salió.
--
-- __Los dos juntos y no dos campos sueltos__, por el mismo criterio que
-- 'LapProgress': son un solo hecho. Separarlos dejaría representable
-- «procedencia sin estado», que nadie emite, y obligaría a cada lector a casar
-- cuatro combinaciones en vez de dos.
data StateReading = StateReading
  { srState :: SessionState
  , srBasis :: StateBasis
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StateReading
instance FromJSON StateReading

-- | Una bandera que la banda dibuja en vez de nombrar.
data BandFlag = YellowFlag | RedFlag | ChequeredFlag
  deriving stock (Eq, Show)

-- | Lo que se lee al pasar el ratón por encima de una bandera.
flagName :: BandFlag -> Text
flagName YellowFlag    = "Bandera amarilla"
flagName RedFlag       = "Bandera roja"
flagName ChequeredFlag = "Bandera a cuadros"

-- | Una pieza del sitio del estado: lo que tiene símbolo va dibujado y lo demás,
-- con palabra.
data BandPiece = PieceWord Text | PieceFlag BandFlag
  deriving stock (Eq, Show)

-- | Lo que se enseña en el sitio del estado: el estado de la sesión y, detrás, el de
-- la pista o la cuenta hasta que vuelva a salir (el texto de 'countdownText').
--
-- __La pista solo con la sesión por empezar o en marcha__: con la bandera, la roja o
-- la sesión acabada no rueda nadie, y la foto del feed arrastra hasta el anuncio de
-- la siguiente la última amarilla de la anterior (medido el 2026-10-05). __La cuenta,
-- solo con la sesión parada__ ('sessionHalted'), así que nunca coinciden.
--
-- Sin estado, nada: la marca de 'bandMark' sale sola.
bandPieces :: Maybe SessionState -> Maybe TrackCondition -> Maybe Text -> [BandPiece]
bandPieces state track count = maybe [] statePiece state <> trackPieces <> countPieces
  where
    countPieces
      | maybe False sessionHalted state = maybe [] (pure . PieceWord) count
      | otherwise                       = []

    statePiece SessionChequered = [PieceFlag ChequeredFlag]
    statePiece SessionRedFlag   = [PieceFlag RedFlag]
    statePiece s                = [PieceWord (sessionStateWord s)]

    trackPieces
      | state `elem` [Just SessionInactive, Just SessionStarted] = maybe [] (pure . trackPiece) track
      | otherwise                                                 = []

    trackPiece TrackYellow    = PieceFlag YellowFlag
    trackPiece TrackRed       = PieceFlag RedFlag
    trackPiece TrackSafetyCar = PieceWord "Safety Car"
    trackPiece TrackVsc       = PieceWord "VSC"
    trackPiece TrackVscEnding = PieceWord "VSC termina"

-- | La palabra de un hueco del sitio del estado; vacía si el hueco es una bandera o
-- no hay nada.
pieceWord :: Maybe BandPiece -> Text
pieceWord (Just (PieceWord t)) = t
pieceWord _                    = ""

-- | La bandera de un hueco del sitio del estado, si es una.
pieceFlag :: Maybe BandPiece -> Maybe BandFlag
pieceFlag (Just (PieceFlag f)) = Just f
pieceFlag _                    = Nothing

-- | El separador entre las piezas: solo cuando hay dos.
pieceSeparator :: [BandPiece] -> Text
pieceSeparator ps
  | length ps > 1 = " · "
  | otherwise     = ""

-- | La marca que va detrás de las piezas del sitio del estado.
--
-- __La marca se cuenta y no se suma__: un asterisco es un estado deducido y dos es
-- una sesión conservada, y cuando concurren manda la segunda. Lo que significa cada
-- una no cabe en un carácter: lo dice 'bandNote'.
--
-- __Sin piezas la marca sale sola__, para que el aviso siempre tenga dónde
-- colgarse: una sesión conservada puede no traer estado.
--
-- __Lo desconocido no lleva marca de deducido__ aunque sea una palabra rara: llegó
-- de la fuente, así que es tan oído como los otros.
bandMark :: Bool -> Maybe StateReading -> Text
bandMark kept reading
  | kept              = "**"
  | isDerived reading = "*"
  | otherwise         = ""

-- | Qué aclara la marca. __Cadena vacía cuando no hay nada que aclarar__, y eso es
-- lo que deja el botón inerte.
--
-- Recibe la edad en segundos cuando lo que se enseña es conservado, y si el estado
-- salió del calendario. __Los dos hechos se componen__ porque con dos asteriscos el
-- de lo deducido deja de verse, y esto es el único sitio donde puede decirse.
bandNote :: Maybe Int -> Bool -> Text
bandNote age derived =
  T.intercalate ". " (catMaybes [keptPart, derivedPart])
  where
    keptPart = (\n -> "Sesión de hace " <> formatCountdown n) <$> age
    derivedPart
      | derived   = Just derivedNote
      | otherwise = Nothing

-- | Si un estado salió de la hora de fin del calendario y no de la fuente.
isDerived :: Maybe StateReading -> Bool
isDerived = maybe False ((== Derived) . srBasis)

-- | La palabra que se lee por cada estado.
--
-- __No es 'sessionStateLabel'__, que da el valor de cable y viaja tal cual. Ésta
-- es prosa y va en el idioma de la página; aquélla es el dato.
--
-- __Lo que no se reconoce sale crudo__, con el texto que la fuente mandó: es para
-- lo que 'SessionUnknown' lo guarda, y traducirlo sería inventar una palabra para
-- algo que aún no sabemos qué es.
sessionStateWord :: SessionState -> Text
sessionStateWord SessionInactive     = "Por empezar"
sessionStateWord SessionStarted      = "En marcha"
sessionStateWord SessionChequered    = "Bandera a cuadros"
sessionStateWord SessionRedFlag      = "Bandera roja"
sessionStateWord (SessionRedEnded p) = p <> " terminada con roja"
sessionStateWord SessionFinalised    = "Finalizada"
sessionStateWord (SessionUnknown t)  = t

-- | Por qué vuelta va la sesión y de cuántas.
--
-- __Los dos juntos y no dos campos sueltos__, porque son un solo hecho: o la sesión
-- cuenta vueltas o no las cuenta. Separarlos dejaría representable «total sin
-- actual», que el feed no produce, y obligaría a cada lector a casar cuatro
-- combinaciones en vez de una.
data LapProgress = LapProgress
  { lpCurrent :: Int
  , lpTotal   :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LapProgress
instance FromJSON LapProgress

-- | Lo que queda de sesión, ya resuelto al instante en que se sirvió.
--
-- __'scRemaining' son segundos y no un texto formateado__ porque quien lo pinta
-- tiene que poder seguir descontando entre refrescos: de @\"01:23:45\"@ no se resta
-- nada. El formateo es de quien pinta.
--
-- __'scRunning' es la diferencia entre un reloj y una foto de un reloj.__ Con
-- 'False' el número está congelado —es lo que el feed emite al acabar un segmento—
-- y descontarle nada sería inventar.
data SessionClock = SessionClock
  { scRemaining :: Int
  , scRunning   :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SessionClock
instance FromJSON SessionClock

-- | Qué sesión es y por dónde va.
--
-- Es lo que la tabla del directo necesita para decir de qué está hablando, y sale
-- entero del feed sin calcular nada salvo el reloj (ver 'siClock').
--
-- __Las dos ausencias son casos normales y no fallos.__ Las vueltas solo las
-- publica la carrera —medido: 57 mensajes en una y ninguno en una clasificación—,
-- así que cuatro de las cinco sesiones de un fin de semana llegan sin ellas; y el
-- reloj falta si su tema no viene en la foto.
data SessionInfo = SessionInfo
  { siType       :: Text  -- ^ Tipo, tal cual lo nombra el feed (@\"Race\"@, @\"Qualifying\"@).
  , siName       :: Text  -- ^ Nombre de la sesión (@\"Race\"@, @\"Sprint Qualifying\"@).
  , siMeeting    :: Text  -- ^ Gran premio (@\"Spanish Grand Prix\"@).
  , siCircuit    :: Maybe Text
    -- ^ Circuito (@\"Madring\"@). 'Nothing' cuando quien publica la sesión no lo dice.
  , siGmtOffset  :: Maybe Int
    -- ^ Desfase del circuito respecto de UTC, en segundos (@7200@ son dos horas;
    -- negativo al oeste de Greenwich). 'Nothing' cuando quien publica la sesión no lo dice.
  , siState      :: Maybe StateReading
    -- ^ 'Nothing' cuando no se sabe: ni la fuente lo publicó ni el calendario da
    -- para deducirlo. __Es «no se sabe» y no «el emisor lo mandó vacío»__, por el
    -- mismo criterio que 'liveSession' un nivel más arriba.
    --
    -- __Deducirlo tiene un borde que no se cruza.__ Está medido que las horas
    -- previstas mienten justo ahí —una carrera arrancó cuatro minutos después de
    -- la suya y acabó trece antes de la de fin—, así que solo se deduce cuando la
    -- de fin quedó holgadamente atrás, y lo deducido viaja marcado
    -- ('StateBasis').
  , siLaps       :: Maybe LapProgress
    -- ^ 'Nothing' fuera de carrera, que es el caso de cuatro de las cinco sesiones.
  , siClock      :: Maybe SessionClock
    -- ^ Ya resuelto al instante de servir, no como el feed lo publicó: el feed lo
    -- emite dos veces en una carrera entera, así que su valor crudo envejece horas.
  , siPart       :: Maybe Int
    -- ^ La parte de una clasificación, de @1@ en adelante. 'Nothing' fuera de
    -- clasificación y antes de que el feed anuncie la primera.
  , siTrack      :: Maybe TrackCondition
    -- ^ Lo que pasa en la pista. 'Nothing' con la pista despejada y cuando la fuente
    -- no lo publica.
  , siCountdown  :: Maybe Countdown
    -- ^ Con bandera a cuadros entre partes o con bandera roja, cuándo vuelve a salir,
    -- si control de carrera lo anunció y aún no ha pasado.
  , siStart      :: Maybe StartNotice
    -- ^ Con la sesión por empezar, si sale tarde. 'Nothing' si nada dice que se
    -- retrase.
  , siEntries    :: [Int]
    -- ^ Cuántos entran en cada parte de una clasificación, en orden (@[22, 16, 10]@).
    -- Vacía fuera de clasificación.
  , siCutOffTime :: Maybe Text
    -- ^ El tiempo del 107 % (@\"1:45.800\"@). __Tras la primera parte sigue llegando
    -- el último__: quien lo enseñe mira 'siPart'.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SessionInfo
instance FromJSON SessionInfo

-- | Lo que pasa en la pista, de los códigos que el feed publica (medidos en once
-- grabaciones). __La roja de la pista no es el estado «Bandera roja»__, que sale de
-- control de carrera: la pista la dio sola con una salida suspendida.
data TrackCondition
  = TrackYellow
  | TrackRed
  | TrackSafetyCar
  | TrackVsc
  | TrackVscEnding
  deriving stock (Eq, Show, Generic)

instance ToJSON TrackCondition
instance FromJSON TrackCondition

-- | De qué sesión habla la página, para enseñárselo a alguien.
--
-- __'siType' no entra.__ Coincide con el nombre en la mitad de las sesiones
-- —medido sobre el calendario de 2026: «Race»\/«Race» y
-- «Qualifying»\/«Qualifying» son 50 de 131— y el nombre ya distingue por sí solo
-- las diez formas que se publican, «Sprint» y «Sprint Qualifying» incluidas.
--
-- __El circuito va entre el gran premio y el nombre__: @Spanish Grand Prix · Madring
-- · Race@.
--
-- __Un campo en blanco no deja separador suelto:__ el gran premio llega vacío
-- cuando quien publica la sesión no lo sabe, y entonces esto es el nombre a secas.
-- Un circuito ausente o vacío se salta igual.
--
-- __La parte de una clasificación va al final__ ('partLabel'): @… · Qualifying · Q2@.
sessionTitle :: SessionInfo -> Text
sessionTitle s =
  T.intercalate " · " $
    filter (not . T.null)
      [siMeeting s, fromMaybe "" (siCircuit s), siName s, maybe "" (partLabel s) (siPart s)]

-- | Cómo se nombra una parte: @Q2@, y @SQ2@ en la clasificación Sprint, que es la
-- única sesión con «Sprint» en el nombre que tiene partes.
partLabel :: SessionInfo -> Int -> Text
partLabel = partName . siName

-- | 'partLabel' con solo el nombre de la sesión.
partName :: Text -> Int -> Text
partName session n = prefix <> T.pack (show n)
  where
    prefix
      | "Sprint" `T.isPrefixOf` session = "SQ"
      | otherwise                       = "Q"

-- | Qué viene después de la sesión que se está enseñando.
--
-- __Los cuatro casos no son un estado y tres excusas:__ cada uno dice algo distinto
-- y la banda los pinta distinto. Fundirlos en un @Maybe@ juntaría «calla a
-- propósito» con «todavía no lo sé», que es la distinción que este repositorio paga
-- por conservar en 'LiveTable.liveSession' y en 'SessionInfo.siState'.
--
-- __Los segundos viajan resueltos al instante de responder__, no como una hora de
-- arranque, por el mismo criterio que 'SessionClock': el navegador nunca compara su
-- reloj con el del servidor, solo descuenta desde lo que recibió.
--
-- __La etiqueta viene armada y no en piezas.__ Elegir entre el gran premio y el
-- nombre de la sesión depende de con qué se compare —la sesión que se enseña al
-- lado—, y quien pinta no tiene por qué volver a decidirlo.
data UpNext
  = NextSilent
    -- ^ La sesión de la izquierda está rodando: la derecha calla y le deja el ancho.
  | NextUnknown
    -- ^ Todavía no se sabe. Es el estado con el que arranca el proceso, antes de que
    -- el calendario llegue.
  | NextStartsIn Int
    -- ^ La sesión de la izquierda aún no ha empezado, y lo que falta es para ella.
    -- Sin etiqueta: ya está nombrada al lado.
  | NextAfter Text Int
    -- ^ La siguiente, con su etiqueta y los segundos que faltan.
  | NextDelayed
    -- ^ La de la izquierda ya debería haber salido, o control de carrera dijo que
    -- sale tarde, y no hay hora nueva que contar.
  | NextAnnounced Countdown
    -- ^ La de la izquierda sale tarde, a la hora que anunció control de carrera.
  deriving stock (Eq, Show, Generic)

instance ToJSON UpNext
instance FromJSON UpNext

-- | Una cuenta atrás a la hora que anunció control de carrera: @Q2 en 1:44 · 06:29 (anunciada)@.
--
-- __La etiqueta viene armada__, como en 'NextAfter': «Q2», «SQ3», «Reanuda», «Vuelta
-- de formación», «Salida». __Los segundos viajan resueltos al responder__, como en
-- 'UpNext'; la hora del final la pone quien pinta, en la suya ('countdownText').
data Countdown = Countdown
  { cdLabel   :: Text
  , cdSeconds :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Countdown
instance FromJSON Countdown

-- | Lo que se sabe de una salida que no llega a su hora, mientras la sesión está por
-- empezar.
data StartNotice
  = StartDelayed            -- ^ Sale tarde y no hay hora nueva (o la anunciada ya pasó).
  | StartAnnounced Countdown
  deriving stock (Eq, Show, Generic)

instance ToJSON StartNotice
instance FromJSON StartNotice

-- | La cuenta en texto, con la hora local del final: @Q2 en 1:44 · 06:29 (anunciada)@. Recibe los
-- segundos del día locales de ahora; la hora da la vuelta a medianoche.
countdownText :: Int -> Countdown -> Text
countdownText nowOfDay c =
  cdLabel c <> " en " <> formatClock ClockCompact (cdSeconds c) <> " · " <> hhmm <> " (anunciada)"
  where
    end        = (nowOfDay + max 0 (cdSeconds c)) `mod` 86400
    hhmm       = pad (end `div` 3600) <> ":" <> pad ((end `mod` 3600) `div` 60)
    pad n      = T.justifyRight 2 '0' (T.pack (show n))

-- | La misma cuenta @k@ segundos después, como 'catchUp'. No baja de cero.
countdownAfter :: Int -> Countdown -> Countdown
countdownAfter k c = c {cdSeconds = max 0 (cdSeconds c - max 0 k)}

-- | Lo que se lee a la derecha de la banda.
--
-- __'NextSilent' da cadena vacía y no una raya__, por el criterio de
-- 'statusLabel': la raya significa «nadie dio este dato», y aquí sí se sabe — es que
-- se calla a propósito para dejarle el ancho a la sesión que rueda.
--
-- __Lo que no se sabe todavía se dice con puntos suspensivos__ y no en blanco: sin
-- ellos, el arranque del proceso y una sesión rodando se verían igual.
--
-- __La sesión que aún no empieza no se nombra__: está escrita al lado, en la misma
-- banda, y repetirla gastaría el ancho en decir dos veces lo mismo.
--
-- __Con la cuenta en 0 dice «arrancando…»__, en 'NextStartsIn' y en 'NextAfter': la
-- cuenta llega a 0 a la hora del calendario y la sesión arranca cuando lo dice el feed,
-- con su diferido. 'NextAnnounced' sigue con su cuenta y su hora.
--
-- Recibe los segundos del día locales de ahora, para la hora de 'NextAnnounced'.
upNextLabel :: Int -> UpNext -> Text
upNextLabel _ NextSilent        = ""
upNextLabel _ NextUnknown       = "Próxima: …"
upNextLabel _ (NextStartsIn n)
  | n <= 0                      = startingLabel
  | otherwise                   = "empieza en " <> formatCountdown n
upNextLabel _ (NextAfter l n)
  | n <= 0                      = l <> " · " <> startingLabel
  | otherwise                   = l <> " · en " <> formatCountdown n
upNextLabel _ NextDelayed       = "Salida retrasada"
upNextLabel t (NextAnnounced c) = countdownText t c

-- | Lo que dice la banda cuando la cuenta hacia una sesión ya llegó a 0 y la sesión aún no
-- ha arrancado ('upNextLabel').
startingLabel :: Text
startingLabel = "arrancando…"

-- | La misma cuenta atrás un segundo después.
--
-- __Existe porque el refresco es de diez segundos y la cuenta es de uno.__ El
-- backend resuelve los segundos al responder, y quien pinta los descuenta entre
-- respuestas en vez de verlos saltar de diez en diez — el mismo reparto que
-- 'SessionClock' declara para el reloj de sesión.
--
-- __No baja de cero__ ni inventa un estado nuevo al llegar: lo que hay después de
-- que la cuenta se agote lo dice la respuesta siguiente, no esta función.
tickDown :: UpNext -> UpNext
tickDown = catchUp 1

-- | La misma cuenta atrás @k@ segundos después: lo que se enseña con @k@ segundos de
-- retraso, puesto a la hora del calendario. Con @k <= 0@ no cambia; no baja de cero.
catchUp :: Int -> UpNext -> UpNext
catchUp k (NextStartsIn n)  = NextStartsIn (max 0 (n - max 0 k))
catchUp k (NextAfter l n)   = NextAfter l (max 0 (n - max 0 k))
catchUp k (NextAnnounced c) = NextAnnounced (countdownAfter k c)
catchUp _ other             = other

-- | Lo que dice la derecha de la banda según la tabla que se enseña: 'NextUnknown'
-- mientras no ha llegado ninguna, que es también con lo que arranca la cuenta de la
-- página. Si antes de la primera respuesta valiera otra cosa, una primera respuesta
-- igual a ella no se vería como cambio y la cuenta se quedaría en «Próxima: …».
shownNext :: Maybe LiveTable -> UpNext
shownNext = maybe NextUnknown liveNext

-- | La vuelta en la banda: @Vuelta 23/57@.
lapLabel :: LapProgress -> Text
lapLabel lp = "Vuelta " <> T.pack (show (lpCurrent lp)) <> "/" <> T.pack (show (lpTotal lp))

-- | Si la banda enseña el reloj. Nunca en una carrera ni en una Sprint —las dos
-- llegan con tipo @Race@, y son las únicas que publican vueltas—, porque ahí el
-- reloj es el tope de la sesión y no lo que le queda.
showsClock :: SessionInfo -> Bool
showsClock s = siType s /= "Race" && null (siLaps s)

-- | El reloj de una sesión que enseña la banda: el suyo, salvo donde 'showsClock' lo
-- calla.
shownClock :: SessionInfo -> Maybe SessionClock
shownClock s
  | showsClock s = siClock s
  | otherwise    = Nothing

-- | Lo que dice la derecha de la banda: la próxima sesión y, mientras la que se
-- enseña rueda ('NextSilent'), su vuelta o, si no tiene, su reloj. Recibe los
-- segundos del día locales de ahora, como 'upNextLabel'.
bandRight :: Int -> UpNext -> Maybe LapProgress -> Maybe SessionClock -> Text
bandRight _ NextSilent laps clock = maybe (maybe "" clockLabel clock) lapLabel laps
bandRight t next _ _              = upNextLabel t next

-- | El reloj en la banda: @Quedan 12:34@, con horas solo a partir de una.
clockLabel :: SessionClock -> Text
clockLabel c = "Quedan " <> formatClock ClockCompact (scRemaining c)

-- | El mismo reloj un segundo después, por el reparto de 'tickDown': baja solo si
-- corre, y no baja de cero.
tickClock :: SessionClock -> SessionClock
tickClock c
  | scRunning c = c {scRemaining = max 0 (scRemaining c - 1)}
  | otherwise   = c

-- | La sesión mientras la página espera a tener algo con el retraso pedido: se sabe
-- cuál es, pero su estado, su vuelta, su reloj, su parte, su pista y su 107 % todavía
-- no se enseñan.
waitingSession :: SessionInfo -> SessionInfo
waitingSession s =
  s { siState = Nothing, siLaps = Nothing, siClock = Nothing, siPart = Nothing
    , siTrack = Nothing, siCountdown = Nothing, siStart = Nothing
    , siCutOffTime = Nothing }

-- | La tabla mientras la página espera con el diferido dado (en segundos): la sesión según
-- 'waitingSession', sin filas y sin stints. Lo que viene después sí se dice, salvo si la
-- sesión acabó hace menos del diferido ('liveEndedAgo'): entonces 'liveNext' es
-- 'NextSilent', porque cómo acabó todavía no se enseña.
waitingTable :: Int -> LiveTable -> LiveTable
waitingTable delay t =
  t { liveSession = waitingSession <$> liveSession t, liveRows = [], liveStints = []
    , liveNext = if maybe False (< delay) (liveEndedAgo t) then NextSilent else liveNext t }

-- | Qué significa un asterisco.
--
-- Vive aquí y no en el widget por el criterio de 'statusLabel', y __se enseña al
-- pulsar y al pasar por encima__: en un teléfono no hay hover, así que un aviso que
-- solo apareciera ahí no existiría en la mitad de las pantallas.
derivedNote :: Text
derivedNote = "Estado previsto por el calendario"

-- | Lo que sirve @GET \/api\/live@: la tabla y de qué sesión es.
--
-- __El dato de sesión envuelve las filas en vez de viajar en cabeceras__ porque es
-- contenido y no metadato, y porque no cabe en una fila. Decidido el 2026-09-13.
-- Las cabeceras de 'Common.Origin' siguen siendo lo que eran —de dónde salió el
-- dato—, que sí es metadato.
--
-- No se llama @LiveTiming@ porque ese nombre ya es el constructor de 'WidgetType'
-- que identifica al widget, y son cosas distintas: aquél dice __qué tarjeta es__ y
-- éste __qué se sirve__.
data LiveTable = LiveTable
  { liveSession  :: Maybe SessionInfo
    -- ^ 'Nothing' cuando las filas no salieron de una sesión que se anuncie: el
    -- feed es la única fuente que la publica, y el dato de ejemplo no salió de
    -- ninguna. __Es «no se sabe» y no «sesión en blanco»__, que son distintos: una
    -- sesión con todos los campos vacíos afirmaría que el emisor los mandó así.
  , liveRows     :: [LiveTimingRow]
  , liveStints   :: [TyreStint]
    -- ^ Los stints de la misma foto que 'liveRows'. Vacío con el dato de
    -- ejemplo, que no los trae.
  , liveNext     :: UpNext
    -- ^ Qué viene después de 'liveSession', __ya resuelto al instante de
    -- responder__.
  , liveEndedAgo :: Maybe Int
    -- ^ Segundos desde que la sesión de 'liveSession' dejó de rodar, resueltos al
    -- responder como 'liveNext'. 'Nothing' si rueda, si no se vio dejar de rodar o
    -- tras un reinicio del servidor.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LiveTable

-- | Una respuesta sin @liveStints@ se lee con la lista vacía, no como un fallo.
instance FromJSON LiveTable where
  parseJSON = withObject "LiveTable" $ \o ->
    LiveTable
      <$> o .:? "liveSession"
      <*> o .:  "liveRows"
      <*> o .:? "liveStints" .!= []
      <*> o .:  "liveNext"
      <*> o .:? "liveEndedAgo"

-- | La vuelta rápida de 1 a 5 coches de una sesión, __en el orden pedido__: el
-- primero es la referencia. La Δ no viaja: se calcula con
-- 'Common.Comparison.deltasAgainst' desde 'ceSectors'.
data LapComparison = MkLapComparison
  { lcEntries   :: [ComparisonEntry]
  , lcSamples   :: Int   -- ^ Muestras por coche en 'ceTrace', ya ajustadas; 0 sin trazas.
  , lcNotice    :: Text  -- ^ Qué se ajustó de lo pedido, o vacío.
  , lcTelemetry :: Maybe TelemetryGap
    -- ^ Con trazas y la telemetría de la sesión incompleta, cuánto cubre y cuándo se
    -- vuelve a pedir; 'Nothing' sin trazas o con ella entera.
  , lcCut       :: Maybe ArchiveCut
    -- ^ Si el archivo de F1 de la sesión está cortado, dónde acaba; 'Nothing' si llegó
    -- entera.
  , lcSession   :: Maybe Text
    -- ^ La clave de la sesión de la que es ('Common.Session.renderSessionKey'); 'Nothing'
    -- si no se sabe.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON LapComparison

-- | Sin @lcTelemetry@, @lcCut@ o @lcSession@, o con @null@, es 'Nothing': lo grabado antes de que
-- existieran se sigue leyendo.
instance FromJSON LapComparison where
  parseJSON = withObject "LapComparison" $ \o ->
    MkLapComparison
      <$> o .:  "lcEntries"
      <*> o .:  "lcSamples"
      <*> o .:  "lcNotice"
      <*> o .:? "lcTelemetry"
      <*> o .:? "lcCut"
      <*> o .:? "lcSession"

-- | Dónde acaba el archivo de F1 de una sesión que no llegó entera: su última vuelta y,
-- si su resultado trae más, cuántas tuvo ('Nothing' si no se sabe, como en una Q). En
-- JSON, @lastLap@ y @laps@, como lo emite el microservicio.
data ArchiveCut = MkArchiveCut
  { acLastLap :: Int
  , acLaps    :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ArchiveCut where
  toJSON c = object ["lastLap" .= acLastLap c, "laps" .= acLaps c]

instance FromJSON ArchiveCut where
  parseJSON = withObject "ArchiveCut" $ \o ->
    MkArchiveCut <$> o .: "lastLap" <*> o .:? "laps"

-- | La telemetría incompleta de una sesión: qué fracción del tramo de sus vueltas
-- cubre, de 0 a 1, y la hora UTC (ISO 8601, sin fracción) a la que el microservicio
-- la vuelve a pedir. En JSON, @coverage@ y @retryAt@, como la emite el microservicio.
data TelemetryGap = MkTelemetryGap
  { tgCoverage :: Double
  , tgRetryAt  :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TelemetryGap where
  toJSON g = object ["coverage" .= tgCoverage g, "retryAt" .= tgRetryAt g]

instance FromJSON TelemetryGap where
  parseJSON = withObject "TelemetryGap" $ \o ->
    MkTelemetryGap <$> o .: "coverage" <*> o .: "retryAt"

-- | Un coche de la comparación.
--
-- La identidad va __por partida doble__: el número de coche, que es lo que acepta
-- el query, y el acrónimo, que es lo que se pinta; solo el microservicio conoce la
-- traducción (2026-08-05).
--
-- Un coche __sin vuelta__ llega con 'ceSectors' a 'Nothing', 'ceLap' vacío y sin
-- fronteras ni trazas.
data ComparisonEntry = MkComparisonEntry
  { ceCar       :: Text                           -- ^ Número de coche (p. ej. @"16"@).
  , ceDriver    :: Text                           -- ^ Acrónimo (p. ej. @"LEC"@).
  , ceLap       :: Text                           -- ^ Tiempo de vuelta ya formateado, o vacío.
  , cePart      :: Maybe Text                     -- ^ @"Q1"@, @"Q2"@ o @"Q3"@ en una clasificación (@"SQ1"@… en la Sprint); sin vuelta en la parte que se pidió, esa parte.
  , ceSectors   :: Maybe (Double, Double, Double) -- ^ Los tres sectores publicados, en segundos.
  , ceFrontiers :: Maybe (Double, Double)         -- ^ Dónde cruzó S1 y S2, en metros; solo con trazas.
  , ceTrace     :: [TracePoint]                   -- ^ 'lcSamples' muestras repartidas por posición.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ComparisonEntry
instance FromJSON ComparisonEntry

-- | Una muestra de la vuelta de un coche, contada desde la línea.
data TracePoint = MkTracePoint
  { ctTime     :: Double  -- ^ Segundos.
  , ctDistance :: Double  -- ^ Metros, integrados por FastF1 desde la velocidad.
  , ctSpeed    :: Double  -- ^ km\/h.
  , ctThrottle :: Double  -- ^ 0–1.
  , ctBrake    :: Double  -- ^ 0 o 1.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TracePoint
instance FromJSON TracePoint

-- | Un coche de la parrilla de una sesión: el par número↔acrónimo, con el equipo.
--
-- Es el __estado final__ del desajuste de vocabularios que 'LapComparison'
-- resolvió a medias (2026-08-05). Allí el número viaja
-- __dentro de lo mostrado__, así que el consumidor sabe de qué coches habla lo
-- que pinta pero no qué otros hay; aquí la traducción se publica entera, que es
-- lo que permite pedir datos de un coche que todavía no se ha visto.
--
-- __La lista es la de una sesión concreta__, no la del campeonato: un piloto
-- sustituto o un tercer coche en libres la cambian, y por eso el backend la
-- cachea por @session_key@.
--
-- 'deCode' puede __repetir__ el número cuando FastF1 no resuelve el acrónimo
-- (fallback de @_driver_label@ en @telemetry-service@): el coche está en la
-- sesión aunque no se sepa quién lo lleva, y esconderlo daría una parrilla
-- incompleta sin decirlo. 'deTeam' es lo único prescindible de los tres — es
-- decoración (agrupar, colorear), no identidad —, y llega vacío cuando el
-- servicio no lo publica.
data DriverEntry = MkDriverEntry
  { deNumber :: Text  -- ^ Número de coche (p. ej. @"1"@), el que acepta el query.
  , deCode   :: Text  -- ^ Acrónimo (p. ej. @"NOR"@), o el número si no resuelve.
  , deTeam   :: Text  -- ^ Equipo (p. ej. @"McLaren"@), o vacío.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON DriverEntry
instance FromJSON DriverEntry

-- | El estado de la cuenta de F1TV con la que FastF1 abre el archivo de sesiones
-- acabadas, tal como lo juzga el backend al leer el fichero del token. La hora es
-- desde cuándo FastF1 deja de usarlo, en ISO 8601 y UTC.
data F1TVAccount
  = F1TVValid Text
  | F1TVExpired Text
  | F1TVMissing
  | F1TVUnreadable
  deriving stock (Eq, Show)

-- | Viaja como @{"state": …, "until": …}@, con @state@ en @valid@, @expired@,
-- @missing@ o @unreadable@; @until@ solo con los dos primeros. Un estado que no se
-- conoce no decodifica.
instance ToJSON F1TVAccount where
  toJSON = \case
    F1TVValid t    -> object ["state" .= ("valid" :: Text), "until" .= t]
    F1TVExpired t  -> object ["state" .= ("expired" :: Text), "until" .= t]
    F1TVMissing    -> object ["state" .= ("missing" :: Text)]
    F1TVUnreadable -> object ["state" .= ("unreadable" :: Text)]

instance FromJSON F1TVAccount where
  parseJSON = withObject "F1TVAccount" $ \o -> do
    state <- o .: "state"
    case (state :: Text) of
      "valid"      -> F1TVValid <$> o .: "until"
      "expired"    -> F1TVExpired <$> o .: "until"
      "missing"    -> pure F1TVMissing
      "unreadable" -> pure F1TVUnreadable
      _            -> fail ("estado de la cuenta desconocido: " <> T.unpack state)

-- | Stint de neumáticos (periodo con un mismo compuesto).
--
-- Llega de dos fuentes que no cuentan igual: del feed, @tsLaps@ son las vueltas
-- __completadas__ y un stint recién montado tiene 0, con el fin una antes del inicio;
-- de FastF1, de la vuelta de inicio a la de fin incluidas. Nuevo y mismo juego solo
-- los publica el feed: 'Nothing' es «la fuente no lo dice», no «no».
data TyreStint = TyreStint
  { tsDriver   :: Text
  , tsCar      :: Text        -- ^ Número del coche (p. ej. @"1"@).
  , tsCompound :: Text        -- ^ SOFT/MEDIUM/HARD/INTERMEDIATE/WET, o UNKNOWN en el feed.
  , tsStartLap :: Int
  , tsEndLap   :: Int
  , tsLaps     :: Int         -- ^ Vueltas del stint, con la cuenta de su fuente.
  , tsAge      :: Int         -- ^ Vueltas que el juego llevaba al montarlo.
  , tsNew      :: Maybe Bool  -- ^ Juego nuevo.
  , tsSameSet  :: Maybe Bool  -- ^ Vuelve a pista con el juego que ya llevaba.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TyreStint
instance FromJSON TyreStint

-- | A qué entidad de la clasificación pertenece un 'HistoricalStat'.
--
-- La lista que sirve @\/api\/historical@ es __heterogénea__ (pilotos y
-- constructores) y una fila de constructor no tiene acrónimo ni nombre\/apellido,
-- así que el consumidor necesita saber qué proyección de etiqueta aplicar.
-- Decidido el 2026-07-29.
data StatEntity
  = DriverStat
  | ConstructorStat
  deriving stock (Eq, Show, Generic)

instance ToJSON StatEntity
instance FromJSON StatEntity

-- | Estadística histórica de un piloto o de un constructor: __una fila por
-- entidad__, con una columna por métrica (2026-08-24).
--
-- La identidad va estructurada —código, nombre y apellido— y quien consume elige
-- qué enseñar (2026-07-28).
--
-- 'hsEntity' dice de qué clasificación es la fila, y es lo que permite partir la
-- lista que sirve @\/api\/historical@ (2026-07-29). Para un constructor,
-- @hsCode@ = @constructorId@ (p. ej. @"red_bull"@), @hsFamilyName@ = @name@
-- (@"Red Bull"@) y @hsGivenName@ vacío.
--
-- 'hsWins' puede faltar y 'hsPoints' no: un @wins@ ilegible no tira la entidad
-- entera (2026-08-24).
data HistoricalStat = HistoricalStat
  { hsEntity     :: StatEntity  -- ^ Piloto o constructor.
  , hsCode       :: Text    -- ^ Acrónimo del piloto (p. ej. @"VER"@).
  , hsGivenName  :: Text    -- ^ Nombre (p. ej. @"Max"@).
  , hsFamilyName :: Text    -- ^ Apellido (p. ej. @"Verstappen"@).
  , hsPoints     :: Double  -- ^ Puntos de la temporada en curso.
  , hsWins       :: Maybe Double  -- ^ Victorias, @Nothing@ si Jolpica no las publica.
  , hsPosition   :: Maybe Int     -- ^ Puesto oficial, con los empates ya resueltos;
                                  -- @Nothing@ si Jolpica no da un número (un excluido).
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON HistoricalStat
instance FromJSON HistoricalStat

-- | Tipo de widget del dashboard (ver ROADMAP §Fase 2).
--
-- 'HistoricalStats' es __solo la clasificación de pilotos__ desde 2026-08-26, y
-- 'ConstructorStats' es la de constructores. Antes un único 'HistoricalStats'
-- pintaba las dos tablas dentro de la misma tarjeta, así que compartían encabezado
-- y __sitio en la rejilla__: se distinguían pero no se podían colocar por separado.
--
-- __Son dos constructores y no un 'WidgetParams'__: el parámetro le daría a
-- 'WidgetParams' su primer consumidor, pero fijaría su forma antes de que la Fase 6
-- —que es la que va de layouts y de configurar widgets— hubiera decidido cuál es. Un
-- constructor por widget mantiene la invariante que esa fase necesita intacta: una
-- 'WidgetConfig' es __un__ widget. Decidido el 2026-08-26.
--
-- 'WidgetParams' —sesión y pilotos— __no__ discrimina clasificaciones, así que la
-- distinción sigue siendo de constructor y no de parámetro.
data WidgetType
  = LiveTiming
  | LapComparison
  | TelemetryComparison  -- ^ Lap Comparison con el tipo «Telemetría comparativa» fijo.
  | TyreStrategy
  | HistoricalStats   -- ^ Clasificación de __pilotos__ (puntos y victorias).
  | ConstructorStats  -- ^ Clasificación de __constructores__ (puntos y victorias).
  | RaceControlLog    -- ^ «Control de carrera»: los avisos de la sesión.
  | TrackWeather      -- ^ «Tiempo»: el tiempo de la pista.
  | TeamRadioLog      -- ^ «Radio»: las radios de equipo de la sesión.
  | Custom
  deriving stock (Eq, Show, Generic)

instance ToJSON WidgetType
instance FromJSON WidgetType

-- | Con qué elección de sesión y de piloto(s) arranca un widget. 'Nothing' en un
-- campo significa __omitir el parámetro__, o sea el default del endpoint.
--
-- __Es espejo de 'Common.Route' y no una forma nueva__: @comparisonPathFor@ empieza
-- por @'Maybe' 'Text' -> 'Maybe' 'Text'@, con el mismo significado del 'Nothing'
-- desde el 2026-08-01. El por qué está en la decisión del 2026-09-01 (b).
--
-- __Es la semilla del estado del widget, no su sustituto.__ Los dos @\<select\>@
-- de 'Widgets.Comparison' siguen sosteniendo la elección viva en un @Dynamic@;
-- esto es con qué se monta. Con 'noParams' el render es el de siempre.
--
-- __La forma es abierta a propósito, y eso es lo que hay que saber al leer un
-- campo:__ nada ata 'wpDrivers' a 'LapComparison',
-- así que un widget puede leer un campo que no le corresponde. El tipo no lo
-- impide.
data WidgetParams = WidgetParams
  { wpSession :: Maybe Text
    -- ^ Valor de @?session=@: una clave de sesión (p. ej. @"2026-05-R"@).
  , wpDrivers :: Maybe Text
    -- ^ Valor de @?drivers=@ de comparación, __ya compuesto__: números de
    -- coche separados por coma, la referencia primero (@"16,1"@). El tipo no
    -- limita cuántos; hoy lo compone @Common.Route.driversParam@, con dos.
  }
  deriving stock (Eq, Show, Generic)

-- El récord tiene instancias genéricas, y el 'FromJSON' genérico lee la clave
-- ausente de un campo 'Maybe' como 'Nothing' (@omittedField@): un parámetro nuevo
-- no costará migración del layout guardado.
instance ToJSON WidgetParams
instance FromJSON WidgetParams

-- | 'WidgetParams' sin ninguna elección: los dos campos en 'Nothing', o sea
-- «cada endpoint con su default». Es lo que monta una 'WidgetConfig' que no
-- configura nada, y el motivo de que añadir el récord no cambie el render.
noParams :: WidgetParams
noParams = WidgetParams
  { wpSession = Nothing
  , wpDrivers = Nothing
  }

-- | Configuración de un widget dentro de un 'Layout'.
--
-- 'widgetId' lo pone __quien construye el 'Layout'__ y es opaco: único dentro del
-- 'Layout' y estable frente a reordenar, ocultar y editar parámetros. Que sea
-- explícito es lo que hace referenciable a un widget: sin él la identidad sería el
-- tipo y dos widgets del mismo tipo colisionarían. La unicidad es __convención y no tipo__:
-- @['WidgetConfig']@ admite ids repetidos. Decidido el 2026-09-01.
--
-- __Los cuatro últimos campos son el lienzo libre__
-- (2026-09-03): cada widget lleva posición y tamaño __propios, independientes de
-- los demás__, que es lo que descarta la lista plana y el árbol de particiones.
-- Los huecos vacíos son legales y el orden de la lista __ya no coloca nada__.
--
-- __La unidad es 1\/120 del contenedor, y no la centésima__
-- (2026-09-04). La rejilla del imán es de 24×24, y 120\/24 = 5 __exacto__ mientras
-- 100\/24 = 4.166… obligaba a pasos alternos de 4 y de 5. Con 120 caen en celda
-- la mitad (60), el tercio (40), el cuarto (30) y el sexto (20); el quinto es 24,
-- exacto como número aunque el imán no lo alcance.
--
-- La aritmética que gobierna estos cuatro campos —pegar a la rejilla, el ancho
-- mínimo, y si un widget cabe donde dice estar— vive en "Common.Layout", que es
-- pura y sí tiene suite. __Nada aquí la impone:__ el récord admite un
-- @wcX + wcW > 120@, igual que admite ids repetidos.
data WidgetConfig = WidgetConfig
  { widgetId      :: WidgetId
  , widgetType    :: WidgetType
  , params        :: WidgetParams
  , widgetVisible :: Bool
    -- ^ Si el widget se monta. El oculto __conserva sus parámetros y su sitio en
    -- el lienzo__, que es la razón de que sea un campo y no una lista aparte en
    -- 'Layout': el desplegable puede listar todas las opciones recorriendo una
    -- sola lista.
  , widgetGroups  :: [GroupId]
    -- ^ Los grupos del 'Layout' en los que está, __en el orden en que se
    -- muestran__; vacía si va suelto. La membresía la declara el autor y no
    -- depende de dónde esté la tarjeta. Un id que no esté en 'layoutGroups' no
    -- es ningún grupo: "Common.Group" lo ignora.
  , wcX           :: Int
    -- ^ Borde izquierdo, en 1\/120 del __ancho__ del contenedor.
  , wcY           :: Int
    -- ^ Borde superior, en 1\/120 del __alto__.
  , wcW           :: Int
    -- ^ Ancho, en 1\/120 del ancho del contenedor.
  , wcH           :: Int
    -- ^ Alto, en 1\/120 del alto del contenedor.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON WidgetConfig
instance FromJSON WidgetConfig

-- | Un grupo de tarjetas: las que están en él comparten sus parámetros, estén
-- donde estén en el lienzo. Lo que una tarjeta hace con ellos lo calcula
-- "Common.Group".
data CardGroup = CardGroup
  { groupId      :: GroupId
  , groupName    :: Text
  , groupDrivers :: [Text]
    -- ^ Siglas de los pilotos que destaca (p. ej. @["LEC"]@), como
    -- "Common.Pilots"; vacía si no destaca a nadie.
  , groupSession :: Maybe Text
    -- ^ La sesión que se suma a las que la tarjeta ya enseña: un código (@FP1@,
    -- relativa al GP que se ve) o una clave (@2026-21-FP1@, fija), como los lee
    -- "Common.Group"; 'Nothing' si no suma ninguna.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CardGroup
instance FromJSON CardGroup

-- | Conjunto de widgets organizados en una pantalla.
data Layout = Layout
  { layoutId     :: LayoutId
  , widgets      :: [WidgetConfig]
  , layoutGroups :: [CardGroup]
    -- ^ Los grupos que las tarjetas pueden nombrar en 'widgetGroups'.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Layout
instance FromJSON Layout
