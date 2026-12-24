module Main (main) where

import           Common.Carry                (Hand (..), Held (..), Scene (..),
                                              heldStyle)
import           Common.Chart                (chartHeight)
import           Common.Comparison           (Added (..), Baseline (..),
                                              ChartType (..), Curve (..),
                                              LapChoice (..), Layer (..),
                                              LiveCard (..), LiveEntry (..),
                                              Pair (..), WithGroups (..),
                                              chartTypeTraces,
                                              chartTypesInOrder, defaultAxis,
                                              deltaFormula, markedRule,
                                              pairWith)
import           Common.ComparisonCard       (CardControl (..), defaultControl,
                                              rowHeight)
import           Common.FixedLayouts         (cfg, qualy, race, raceOverview,
                                              strategy)
import           Common.Layout               (catalog, minHeightFor,
                                              minWidthFor, slotStyle)
import           Common.Origin               (Origin (..), Source (..),
                                              Sourced (..))
import           Common.Pair                 (CardPair (..), Junction (..))
import           Common.RaceControl          (MessageKind (..),
                                              RaceControl (..))
import           Common.Radio                (RadioMessage (..))
import           Common.Saved                (Shown (..), factoryShown,
                                              sameShown)
import           Common.Session              (SeasonRace (..),
                                              SeasonSession (..),
                                              SessionCode (..), SessionKey (..),
                                              readSessionKey)
import           Common.Shown                (Fetched (..), Indicator (..),
                                              Poll (..), noticesHeldLabel,
                                              pollIdle, radioHeldLabel,
                                              readingsHeldLabel)
import           Common.Traces               (TraceRows (..), channelsInOrder,
                                              traceChannels, tracesHeight)
import           Common.Types                (ComparisonEntry (..),
                                              DriverEntry (..),
                                              HistoricalStat (..),
                                              LapComparison (..),
                                              LapProgress (..), Layout (..),
                                              LiveTable (..),
                                              LiveTimingRow (..),
                                              SessionInfo (..),
                                              SessionState (..),
                                              StatEntity (..), StateBasis (..),
                                              StateReading (..),
                                              TelemetryGap (..), UpNext (..),
                                              WidgetConfig (..), WidgetId (..),
                                              WidgetType (..), emptyLiveRow)
import           Common.TyreStrategy         (SetRow, setRows)
import           Common.Weather              (Gauge (..), Plot (..),
                                              Weather (..), WeatherReading (..),
                                              plots)
import           Data.List                   (find, nub)
import qualified Data.Map                    as Map
import           Data.Maybe                  (isJust)
import qualified Data.Set                    as Set
import qualified Data.Text                   as T
import           Test.Hspec
import           Test.QuickCheck

import qualified Client.Helper               as CH
import qualified Pages.Dashboard.Helper      as D
import qualified Widgets.Comparison.Helper   as C
import qualified Widgets.Fetched.Helper      as F
import qualified Widgets.Historical.Helper   as H
import           Widgets.Live.Helper         (indicatorOf, liveAside,
                                              missingTitle, sessionOf, stateOf)
import qualified Widgets.LiveTiming.Helper   as LT
import qualified Widgets.RaceControl.Helper  as RC
import qualified Widgets.Radio.Helper        as RA
import qualified Widgets.TyreStrategy.Helper as TS
import qualified Widgets.Weather.Helper      as W

main :: IO ()
main = hspec $ do
  comparisonSpec
  liveTimingSpec
  tyreStrategySpec
  raceControlSpec
  radioSpec
  fetchedSpec
  weatherSpec
  liveSpec
  historicalSpec
  dashboardSpec
  clientSpec

clientSpec :: Spec
clientSpec = describe "Client.Helper" $ do
  let body = Just "[1,2]"
  it "un 200 con cuerpo que se entiende, el valor; sin cuerpo o sin entenderlo, no" $
    [ CH.fetchedFrom 200 body, CH.fetchedFrom 200 Nothing, CH.fetchedFrom 200 (Just "no") ]
      `shouldBe` [Got [1, 2 :: Int], NotFetched, NotFetched]

  it "un 404 es Absent, traiga lo que traiga" $
    property $ \txt -> CH.fetchedFrom 404 (T.pack <$> txt) === (Absent :: Fetched [Int])

  it "cualquier otro código es un fallo, aunque el cuerpo se entienda" $
    property $ \code -> code /= 200 && code /= 404 ==>
      CH.fetchedFrom code body === (NotFetched :: Fetched [Int])
        .&&. CH.decodedFrom code body === (Nothing :: Maybe [Int])

  it "decodedFrom de un 404 tampoco da nada" $
    CH.decodedFrom 404 body `shouldBe` (Nothing :: Maybe [Int])

dashboardSpec :: Spec
dashboardSpec = describe "Pages.Dashboard.Helper" $ do
  let fixed = concatMap widgets [raceOverview, qualy, strategy]
      lap = cfg (WidgetId "lap-comparison") LapComparison (60, 0, 60, 85)
      moved = lap {wcX = 30}
  describe "slotClass" $
    it "de los siete slots de los layouts fijos, la esquina la tocan tres" $
      [ widgetId w | w <- fixed, D.slotClass w /= "widget-slot" ]
        `shouldBe` map WidgetId ["lap-comparison", "qualy-live-timing", "tyre-strategy"]

  describe "junctionSpots y pairBlocks" $ do
    let live    = cfg (WidgetId "live") LiveTiming (0, 0, 60, 90)
        drivers = cfg (WidgetId "drivers") HistoricalStats (0, 90, 60, 30)
        far     = cfg (WidgetId "far") ConstructorStats (60, 90, 60, 30)
        joined  = CardPair (WidgetId "live") (WidgetId "lap-comparison")
    it "el eslabón va en el centro del tramo que comparten, una vez por junta" $
      D.junctionSpots [live, lap, drivers]
        `shouldBe` [ (joined, Beside, (60, 42.5))
                   , (CardPair (WidgetId "live") (WidgetId "drivers"), Above, (30, 90)) ]

    it "un contorno por bloque, aunque el bloque lleve varios emparejados" $ do
      D.pairBlocks [live, lap, drivers, far] [joined] `shouldBe` [(0, 0, 120, 90)]
      D.pairBlocks [live, lap, drivers, far] [joined, CardPair (WidgetId "drivers") (WidgetId "live")]
        `shouldBe` [(0, 0, 120, 120)]
      D.pairBlocks [live, drivers] [joined] `shouldBe` [(0, 0, 60, 90)]

    it "el tirador: arriba de las dos, en la junta o en el centro si una va sobre otra" $ do
      let stacked = CardPair (WidgetId "drivers") (WidgetId "live")
          wide    = drivers {wcW = 80}
          self    = CardPair (WidgetId "live") (WidgetId "live")
          apart   = CardPair (WidgetId "drivers") (WidgetId "lap-comparison")
      D.pairHandles [live, lap, drivers] [joined, stacked, self, apart]
        `shouldBe` [(joined, (60, 0)), (stacked, (30, 0))]
      D.pairHandles [lap, live] [CardPair (WidgetId "lap-comparison") (WidgetId "live")]
        `shouldBe` [(CardPair (WidgetId "lap-comparison") (WidgetId "live"), (60, 0))]
      D.pairHandles [live, wide] [stacked] `shouldBe` [(stacked, (40, 0))]
      D.pairHandles [live] [joined] `shouldBe` []

  describe "el separador de la junta" $ do
    let live    = cfg (WidgetId "live") LiveTiming (0, 0, 60, 90)
        far     = cfg (WidgetId "far") ConstructorStats (60, 90, 60, 30)
        joined  = CardPair (WidgetId "live") (WidgetId "lap-comparison")
        board   = [live, lap, far]
        -- Un lienzo de 1200 px: 10 px por unidad.
        held    = D.JunctionHold joined Beside board [joined] (600, 400) (600, 400) (10, 10) False
        at x    = held { D.holdAt = (600 + 10 * x, 400) }
        rects ws = [ (wcX w, wcY w, wcW w, wcH w) | w <- ws ]
    it "el tramo que comparten y su estilo; los que no se tocan no llevan separador" $ do
      D.junctionStrips board [joined, CardPair (WidgetId "lap-comparison") (WidgetId "far")]
        `shouldBe` [(joined, Beside, (60, 0, 85))]
      D.stripStyle Beside (60, 0, 85)
        `shouldBe` "left: calc(60 * 100% / 120); top: calc(0 * 100% / 120); height: calc(85 * 100% / 120)"

    it "solo se coge el de un emparejado que se toca, en un lienzo con tamaño" $ do
      D.grabJunction board [joined] joined (600, 400) (1200, 1200) `shouldBe` Just held
      D.grabJunction board [] joined (0, 0) (1200, 1200) `shouldBe` Nothing
      D.grabJunction board [joined] joined (0, 0) (0, 1200) `shouldBe` Nothing
      D.grabJunction [live, lap {wcX = 65}] [joined] joined (0, 0) (1200, 1200) `shouldBe` Nothing

    it "10 u a la derecha: anchos 70 y 50, altos sin tocar" $
      rects (D.junctionLayout True (at 10))
        `shouldBe` [(0, 0, 70, 90), (70, 0, 50, 85), (60, 90, 60, 30)]

    it "con imán la junta cae en la rejilla; con Alt, de unidad en unidad" $ do
      rects (take 2 (D.junctionLayout True (at 7))) `shouldBe` [(0, 0, 65, 90), (65, 0, 55, 85)]
      rects (take 2 (D.junctionLayout True (at 8))) `shouldBe` [(0, 0, 70, 90), (70, 0, 50, 85)]
      rects (take 2 (D.junctionLayout True (at 7) { D.holdAlt = True }))
        `shouldBe` [(0, 0, 67, 90), (67, 0, 53, 85)]

    it "pasado el mínimo se queda en el último que cabe, a cada lado" $ do
      rects (take 2 (D.junctionLayout True (at 100)))
        `shouldBe` [(0, 0, 95, 90), (95, 0, minWidthFor LapComparison, 85)]
      rects (take 2 (D.junctionLayout False (at (-100))))
        `shouldBe` [(0, 0, minWidthFor LiveTiming, 90), (30, 0, 90, 85)]

    it "soltar deja la junta donde está; Esc, el tablero de cuando se cogió" $ do
      D.stepJunction True Release (at 10) `shouldBe` (Nothing, D.junctionLayout True (at 10))
      D.stepJunction True Cancel (at 10) `shouldBe` (Nothing, board)
      D.stepJunction True (Point (700, 0) False) held
        `shouldBe` (Just held { D.holdAt = (700, 0) }, D.junctionLayout True (at 10))

    it "coger una emparejada por su cabecera la despega de todos sus emparejados" $
      D.unpairCard (WidgetId "live") [joined, CardPair (WidgetId "far") (WidgetId "live"), CardPair (WidgetId "far") (WidgetId "lap-comparison")]
        `shouldBe` [CardPair (WidgetId "far") (WidgetId "lap-comparison")]

  describe "slotAttrs" $ do
    it "sin nada cogido, su clase y el rectángulo con el que la pinta la escena" $
      D.slotAttrs lap (Scene [moved] Nothing Nothing Nothing)
        `shouldBe` Map.fromList [("class", D.slotClass moved), ("style", slotStyle moved)]

    it "sin estar en la escena, su propio rectángulo" $
      D.slotAttrs lap (Scene [] Nothing Nothing Nothing)
        `shouldBe` Map.fromList [("class", D.slotClass lap), ("style", slotStyle lap)]

    it "la que se lleva sigue al puntero, y si ahí no se deja va marcada" $ do
      let held fits = Held (widgetId lap) 1 2 30 40 fits
      [ Map.lookup "class" (D.slotAttrs lap (Scene [lap] (Just (held f)) Nothing Nothing)) | f <- [True, False] ]
        `shouldBe` map Just ["widget-slot widget-slot--held", "widget-slot widget-slot--held widget-slot--blocked"]
      Map.lookup "style" (D.slotAttrs lap (Scene [lap] (Just (held True)) Nothing Nothing)) `shouldBe` Just (heldStyle (held True))

    it "la compañera que se lleva con el tirador sigue al puntero como la cogida" $ do
      let mate fits = Held (widgetId lap) 61 2 60 85 fits
          other     = Held (WidgetId "live") 1 2 60 90 True
      [ Map.lookup "class" (D.slotAttrs lap (Scene [lap] (Just other) Nothing (Just (mate f)))) | f <- [True, False] ]
        `shouldBe` map Just ["widget-slot widget-slot--held", "widget-slot widget-slot--held widget-slot--blocked"]
      Map.lookup "style" (D.slotAttrs lap (Scene [lap] (Just other) Nothing (Just (mate True)))) `shouldBe` Just (heldStyle (mate True))

    it "otra cogida no cambia la suya" $
      D.slotAttrs lap (Scene [lap] (Just (Held (WidgetId "otra") 1 2 30 40 True)) Nothing Nothing)
        `shouldBe` D.slotAttrs lap (Scene [lap] Nothing Nothing Nothing)

  describe "addCard y dropCard" $ do
    let boards = map widgets [raceOverview, qualy, strategy, race]
    it "en Race Overview no cabe ninguna: el tablero no cambia" $
      [ t | t <- catalog, D.addCard t (widgets raceOverview) /= widgets raceOverview ] `shouldBe` []

    it "en un tablero vacío, arriba a la izquierda, con su mínimo y sin grupos" $
      [ (wcX w, wcY w, wcW w, wcH w, widgetGroups w) | t <- catalog, w <- D.addCard t [] ]
        `shouldBe` [ (0, 0, minWidthFor t, minHeightFor t, []) | t <- catalog ]

    it "la nueva va al final, con un id que no usa ninguna, y las demás no se tocan" $
      [ widgetId w | ws <- boards, w <- ws
      , let rest  = D.dropCard (widgetId w) ws
            added = D.addCard (widgetType w) rest
      , not (init added == rest && widgetId (last added) `notElem` map widgetId ws) ] `shouldBe` []

    it "sacar una tarjeta de fábrica deja hueco para volver a meter su tipo" $
      [ widgetId w | ws <- boards, w <- ws
      , let rest = D.dropCard (widgetId w) ws
      , length (D.addCard (widgetType w) rest) /= length ws ] `shouldBe` []

    it "dropCard quita solo la de ese id" $
      [ map widgetId (D.dropCard (widgetId w) ws) | ws <- boards, w <- ws ]
        `shouldBe` [ [ widgetId v | v <- ws, widgetId v /= widgetId w ] | ws <- boards, w <- ws ]

    it "droppable: la última tarjeta y una que no está no se sacan" $ do
      [ D.droppable [w] (widgetId w) | w <- widgets raceOverview ] `shouldBe` (Nothing <$ widgets raceOverview)
      D.droppable (widgets raceOverview) (WidgetId "no-esta") `shouldBe` Nothing
      [ D.droppable ws (widgetId w) | ws <- boards, w <- ws ]
        `shouldBe` [ if length ws > 1 then Just (widgetId w) else Nothing | ws <- boards, w <- ws ]

  describe "lo de cada tarjeta al sacarla y al montarla" $ do
    -- Lo que hace la capa con la ✕, con «+ Widget ▾» y al montar una tarjeta.
    let close i s = case D.droppable (shownCards s) i of
          Nothing -> s
          Just j  -> s { shownCards        = D.dropCard j (shownCards s)
                       , shownControls     = D.forgetCard j (shownControls s)
                       , shownTableColumns = D.forgetCard j (shownTableColumns s) }
        add t s    = s { shownCards = D.addCard t (shownCards s) }
        start s    = D.cardStart (shownControls s) (shownTableColumns s)
        newest s   = widgetId (last (shownCards s))
        idOf t s   = maybe (WidgetId "falta") widgetId (find ((== t) . widgetType) (shownCards s))
        turn i s   = s { shownControls = Map.insert i turned (shownControls s) }
        order i s  = s { shownTableColumns = Map.insert i cols (shownTableColumns s) }
        turned     = defaultControl { ccBand = not (ccBand defaultControl) }
        cols       = ([T.pack "POS", T.pack "GAP"], [T.pack "TYRE"])
        loaded     = factoryShown raceOverview
        lapId      = idOf LapComparison loaded
        timingId   = idOf LiveTiming loaded

    it "la que vuelve con «Cancelar» se monta con lo de la entrada; con «Restablecer», de fábrica" $ do
      let entry = order timingId (turn lapId loaded)
          out   = close timingId (close lapId entry)
      (start out lapId, start out timingId) `shouldBe` ((defaultControl, Nothing), (defaultControl, Nothing))
      (start entry lapId, start entry timingId) `shouldBe` ((turned, Nothing), (defaultControl, Just cols))
      (start loaded lapId, start loaded timingId) `shouldBe` ((defaultControl, Nothing), (defaultControl, Nothing))

    it "una nueva que reutiliza el id de una sacada nace de fábrica" $
      [ (reused, start back i)
      | t <- [LapComparison, LiveTiming]
      , let room  = close (idOf t loaded) loaded
            mine  = add t room
            i     = newest mine
            back   = add t (close i (order i (turn i mine)))
            reused = newest back == i ]
        `shouldBe` [ (True, (defaultControl, Nothing)) | _ <- [LapComparison, LiveTiming] ]

    it "meter una, cambiarla y sacarla deja el tablero como al entrar" $
      [ sameShown entry (close i (order i (turn i mine)))
      | t <- [LapComparison, LiveTiming]
      , let entry = close (idOf t loaded) loaded
            mine  = add t entry
            i     = newest mine ]
        `shouldBe` [True, True]

historicalSpec :: Spec
historicalSpec = describe "Widgets.Historical.Helper" $ do
  describe "onlyEntity" $
    it "solo las filas de esa clasificación, en su orden" $
      property $ \ks ->
        let rows = zipWith statOf [1 ..] ks
         in H.onlyEntity DriverStat rows === filter ((== DriverStat) . hsEntity) rows
              .&&. length (H.onlyEntity DriverStat rows) + length (H.onlyEntity ConstructorStat rows) === length rows

  describe "pointsLabel" $
    it "sin el .0 que sobra; un medio punto, con su decimal" $
      map (\p -> H.pointsLabel (statOf 1 True) {hsPoints = p}) [393, 12.5, 0, -0.0]
        `shouldBe` ["393", "12.5", "0", "0"]

  describe "winsLabel y positionLabel" $ do
    it "sin dato, la raya y no un cero" $ do
      H.winsLabel (statOf 1 True) {hsWins = Nothing} `shouldBe` "—"
      H.positionLabel (statOf 1 True) {hsPosition = Nothing} `shouldBe` "—"

    it "con dato, el número entero, el cero incluido" $ do
      map (\w -> H.winsLabel (statOf 1 True) {hsWins = Just w}) [0, 7] `shouldBe` ["0", "7"]
      H.positionLabel (statOf 1 True) {hsPosition = Just 3} `shouldBe` "3"

-- | Una fila de piloto (@True@) o de constructor.
statOf :: Int -> Bool -> HistoricalStat
statOf n driver =
  HistoricalStat
    { hsEntity = if driver then DriverStat else ConstructorStat
    , hsCode = T.pack (show n), hsGivenName = "", hsFamilyName = ""
    , hsPoints = 0, hsWins = Nothing, hsPosition = Just n
    }

comparisonSpec :: Spec
comparisonSpec = describe "Widgets.Comparison.Helper" $ do
  describe "step" $ do
    it "una respuesta buena se enseña, haya lo que haya antes" $ do
      C.step (Got (comparisonN 2)) C.Loading `shouldBe` C.Loaded (comparisonN 2)
      C.step (Got (comparisonN 2)) C.Failed `shouldBe` C.Loaded (comparisonN 2)
      C.step (Got (comparisonN 2)) C.NotFound `shouldBe` C.Loaded (comparisonN 2)
      C.step (Got (comparisonN 2)) (C.Loaded (comparisonN 1)) `shouldBe` C.Loaded (comparisonN 2)

    it "un fallo o un 404 con una comparación en pantalla la conserva" $ do
      C.step NotFetched (C.Loaded (comparisonN 1)) `shouldBe` C.Loaded (comparisonN 1)
      C.step Absent (C.Loaded (comparisonN 1)) `shouldBe` C.Loaded (comparisonN 1)

    it "un fallo sin nada que conservar es Failed" $ do
      C.step NotFetched C.Loading `shouldBe` C.Failed
      C.step NotFetched C.Failed `shouldBe` C.Failed

    it "un 404 sin nada que conservar es NotFound" $ do
      C.step Absent C.Loading `shouldBe` C.NotFound
      C.step Absent C.Failed `shouldBe` C.NotFound

    it "una respuesta sin coches es NoData, salvo con una comparación en pantalla, que se conserva" $ do
      let empty = (comparisonN 0) {lcEntries = []}
      map (C.step (Got empty)) [C.Loading, C.Failed, C.NotFound, C.NoData] `shouldBe` replicate 4 C.NoData
      C.step (Got empty) (C.Loaded (comparisonN 1)) `shouldBe` C.Loaded (comparisonN 1)
      C.step (Got (comparisonN 2)) C.NoData `shouldBe` C.Loaded (comparisonN 2)
      C.shownComparison C.NoData `shouldBe` Nothing
      map C.refreshOf [Got empty, Got (comparisonN 1)] `shouldBe` [C.LastFailed, C.Idle]

    it "tras cualquier serie de respuestas se enseña la última buena" $
      property stepsFrom

  describe "shownComparison" $
    it "tras una recarga fallida sigue señalando la comparación anterior" $ do
      let shown = foldl (flip C.step) C.Loading [Got (comparisonN 1), NotFetched]
      C.shownComparison shown `shouldBe` Just (comparisonN 1)
      C.shownComparison C.Failed `shouldBe` Nothing
      C.shownComparison C.NotFound `shouldBe` Nothing
      C.shownComparison C.Loading `shouldBe` Nothing

  describe "refreshOf" $
    it "un fallo o un 404 marcan LastFailed y una respuesta buena, Idle" $ do
      C.refreshOf NotFetched `shouldBe` C.LastFailed
      C.refreshOf Absent `shouldBe` C.LastFailed
      C.refreshOf (Got (comparisonN 1)) `shouldBe` C.Idle

  cardSpec
  gridSpec
  canvasSpec

-- | El lienzo: qué serie se pinta y qué alto mide.
canvasSpec :: Spec
canvasSpec = do
  let both = (comparisonN 0) {lcEntries = map leEntry [entryOf "16" True, entryOf "4" True]}
      refNoLap = (comparisonN 0) {lcEntries = map leEntry [entryOf "16" False, entryOf "4" True]}
      single = (comparisonN 0) {lcEntries = [leEntry (entryOf "16" True)]}
      view t b = C.View t b defaultAxis False Nothing channelsInOrder
      traced = filter chartTypeTraces chartTypesInOrder
      flat = filter (not . chartTypeTraces) chartTypesInOrder
  describe "seriesOf" $
    it "con los dos coches con vuelta, una Δ por frontera; si a uno le falta, ninguna" $ do
      length (C.seriesOf AgainstReference Nothing both) `shouldBe` 4
      C.seriesOf AgainstReference Nothing refNoLap `shouldBe` []

  describe "rowSeries" $
    it "la Δ del coche al frente, en el tipo 1 y en las trazas; sin pulsar, la del primero que no es la base" $ do
      let car n s = MkComparisonEntry n n "1:20.000" Nothing (Just s) Nothing []
          three = (comparisonN 0) {lcEntries = [car "16" (26, 27, 27), car "4" (26, 27.5, 27), car "1" (25, 27, 27)]}
          front f t = (view t AgainstReference) {C.vFront = f}
      C.rowSeries (front (Just "1") SectorDelta) three `shouldBe` [0, -1, -1, -1]
      C.rowSeries (front Nothing SectorDelta) three `shouldBe` [0, 0, 0.5, 0.5]
      C.rowSeries (front (Just "1") TelemetryTraces) three `shouldBe` [0, -1, -1, -1]
      C.rowSeries (front Nothing TelemetryTraces) three `shouldBe` [0, 0, 0.5, 0.5]

  describe "frontPair" $ do
    it "la base y el pulsado, con su rótulo «Δ = RUS − LEC»; sin pulsar, con la base pulsada o con un pulsado ajeno, el primero que no es la base" $ do
      let car n s = MkComparisonEntry n n "1:20.000" Nothing (Just s) Nothing []
          three = (comparisonN 0) {lcEntries = [car "LEC" (26, 27, 27), car "NOR" (26, 27.5, 27), car "RUS" (25, 27, 27)]}
          formula = fmap deltaFormula
      formula (C.frontPair AgainstReference (Just "RUS") three) `shouldBe` Just "RUS − LEC"
      formula (C.frontPair AgainstReference (Just "NOR") three) `shouldBe` Just "NOR − LEC"
      formula (C.frontPair AgainstReference Nothing three) `shouldBe` Just "NOR − LEC"
      formula (C.frontPair AgainstReference (Just "LEC") three) `shouldBe` Just "NOR − LEC"
      formula (C.frontPair AgainstReference (Just "XXX") three) `shouldBe` Just "NOR − LEC"
      formula (C.frontPair AgainstReference (Just "RUS") (comparisonN 0)) `shouldBe` Nothing
    it "sin pulsar, con la base en el 1.º, el 2.º y el 3.º de tres, resta el primero que no es la base" $ do
      let car n s1 = MkComparisonEntry n n "1:20.000" Nothing (Just (s1, 27, 27)) Nothing []
          compared cs = (comparisonN 0) {lcEntries = cs}
          pairOf = fmap (\p -> (deltaFormula p, pairDelta p)) . C.frontPair AgainstFastest Nothing . compared
      pairOf [car "LEC" 24, car "NOR" 25, car "RUS" 26] `shouldBe` Just ("NOR − LEC", [0, 1, 1, 1])
      pairOf [car "LEC" 25, car "NOR" 24, car "RUS" 26] `shouldBe` Just ("LEC − NOR", [0, 1, 1, 1])
      pairOf [car "LEC" 26, car "NOR" 25, car "RUS" 24] `shouldBe` Just ("LEC − RUS", [0, 2, 2, 2])
    it "con dos coches y sin pulsar, el par de los dos, vaya la base la primera o la segunda" $ do
      let car n s1 = MkComparisonEntry n n "1:20.000" Nothing (Just (s1, 27, 27)) Nothing []
          two = [(comparisonN 0) {lcEntries = [car "LEC" a, car "NOR" b]} | (a, b) <- [(24, 25), (25, 24)]]
      [C.frontPair b Nothing c | b <- [AgainstReference, AgainstFastest], c <- two]
        `shouldBe` [pairWith b c | b <- [AgainstReference, AgainstFastest], c <- two]

  describe "groupLaps" $
    it "las vueltas de los pilotos pedidos, en su orden; nada de un fallo" $ do
      let p3 = SessionKey 2026 21 Practice3
          e d = MkComparisonEntry d d "1:35.000" Nothing (Just (27, 32, 36)) Nothing []
          got o = Got (Sourced o Nothing Nothing ((comparisonN 0) {lcEntries = [e "LEC", e "NOR"]}))
      C.groupLaps p3 ["LEC"] (got (Just Fresh)) `shouldBe` [(p3, e "LEC")]
      C.groupLaps p3 ["LEC", "NOR"] (got Nothing) `shouldBe` [(p3, e "LEC"), (p3, e "NOR")]
      C.groupLaps p3 ["LEC"] NotFetched `shouldBe` []

  describe "addedSource" $
    it "«destacado» solo para el coche de una sigla marcada; lo demás, «del grupo»" $ do
      let p1 = SessionKey 2026 21 Practice1
      C.addedSource ["HAM"] (AddedCar "44" "HAM") `shouldBe` "destacado"
      C.addedSource [] (AddedCar "44" "HAM") `shouldBe` "del grupo"
      C.addedSource ["HAM"] (AddedLap p1 "HAM") `shouldBe` "del grupo"

  describe "leftOutNotice" $
    it "una línea por hueco que no cabe, con su origen; sin huecos, nada" $ do
      let q  = SessionKey 2026 21 Qualifying
          g  = WithGroups [] [] [AddedCar "44" "HAM"]
      C.leftOutNotice (Just q) ["HAM"] g `shouldBe` ["HAM, destacado, no cabe: ya hay 5 curvas."]
      C.leftOutNotice (Just q) [] g `shouldBe` ["HAM, del grupo, no cabe: ya hay 5 curvas."]
      C.leftOutNotice (Just q) ["HAM"] (WithGroups [] [] []) `shouldBe` []

  describe "shownItemsOf" $ do
    it "con atajo, la sigla destacada dice «destacado» y la vuelta de otra sesión sigue «del grupo»" $ do
      let p1 = SessionKey 2026 21 Practice1
          q  = SessionKey 2026 21 Qualifying
          e n d = MkComparisonEntry n d "1:35.000" Nothing (Just (27, 32, 36)) Nothing []
          c  = (comparisonN 0) {lcEntries = [e "16" "LEC", e "1" "NOR", e "3" "VER"]}
          g  = WithGroups ["16", "1", "3"] [AddedCar "3" "VER", AddedLap p1 "VER"] [AddedCar "44" "HAM"]
          items = C.shownItemsOf (Just q) ["VER"] g [(p1, e "1" "VER")] (C.Loaded c)
      map (\it -> (C.itKey it, C.itLegend it, C.itHead it, C.itGroup it, C.itCar it)) items
        `shouldBe` [ ("LEC", "LEC", "LEC", False, "16"), ("NOR", "NOR", "NOR", False, "1")
                   , ("VER", "VER, destacado", "VER", True, "3")
                   , ("VER · 2026-21-FP1", "VER · P1, del grupo", "VER · P1", True, "") ]
    it "la tarjeta, y detrás lo de los grupos en su orden: «VER, del grupo» y «VER · P1, del grupo»" $ do
      let p1 = SessionKey 2026 21 Practice1
          q  = SessionKey 2026 21 Qualifying
          e n d = MkComparisonEntry n d "1:35.000" Nothing (Just (27, 32, 36)) Nothing []
          c  = (comparisonN 0) {lcEntries = [e "16" "LEC", e "1" "NOR", e "3" "VER"]}
          g  = WithGroups ["16", "1", "3"] [AddedCar "3" "VER", AddedLap p1 "VER"] [AddedCar "44" "HAM"]
          items = C.shownItemsOf (Just q) [] g [(p1, e "1" "VER")] (C.Loaded c)
      map (\it -> (C.itKey it, C.itLegend it, C.itHead it, C.itGroup it, C.itCar it)) items
        `shouldBe` [ ("LEC", "LEC", "LEC", False, "16"), ("NOR", "NOR", "NOR", False, "1")
                   , ("VER", "VER, del grupo", "VER", True, "3")
                   , ("VER · 2026-21-FP1", "VER · P1, del grupo", "VER · P1", True, "") ]
      C.shownItemsOf (Just q) [] g [] (C.Loaded c) `shouldSatisfy` ((== 3) . length)
      C.shownItemsOf (Just q) [] g [] C.Loading `shouldBe` []
      map (C.leftOutLabel (Just q)) (AddedLap (SessionKey 2025 22 Practice1) "LEC" : wgLeftOut g) `shouldBe` ["LEC · P1 2025", "HAM"]

  describe "rowItems" $ do
    it "una fila por curva: en las trazas, los coches de la tarjeta sin los de los grupos; en el tipo 1, todas" $ do
      let e n d = MkComparisonEntry n d "1:35.000" Nothing (Just (27, 32, 36)) Nothing []
          it' k g = C.Item k k k g "" (e "" k)
          items = [it' "LEC" False, it' "NOR" False, it' "VER" False, it' "HAM" True, it' "LEC · P3" True]
      [ (t, map C.itKey (C.rowItems t False items)) | t <- [minBound .. maxBound] ]
        `shouldBe` [ (SectorDelta, ["LEC", "NOR", "VER", "HAM", "LEC · P3"]), (TelemetryTraces, ["LEC", "NOR", "VER"])
                   , (LapDeltaBars, ["LEC", "NOR", "VER"]) ]
      C.rowItems TelemetryTraces False [it' "LEC" False, it' "HAM" True] `shouldBe` [it' "LEC" False]

    it "en las trazas, las cinco de la tarjeta, con una gráfica o con varias, sin los de los grupos" $ do
      let e n d = MkComparisonEntry n d "1:35.000" Nothing (Just (27, 32, 36)) Nothing []
          it' k g = C.Item k k k g "" (e "" k)
          items = [it' "LEC" False, it' "NOR" False, it' "VER" False, it' "RUS" False, it' "PIA" False, it' "HAM" True]
      map C.itKey (C.rowItems TelemetryTraces True items) `shouldBe` ["LEC", "NOR", "VER", "RUS", "PIA"]
      map C.itKey (C.rowItems TelemetryTraces False items) `shouldBe` ["LEC", "NOR", "VER", "RUS", "PIA"]
      map C.itKey (C.rowItems SectorDelta True items) `shouldBe` map C.itKey items

  describe "edgeNotes" $
    it "la vuelta de otra sesión que se sale del eje de la que se ve: por dónde y su último valor" $ do
      let e d = MkComparisonEntry "16" d "1:35.000" Nothing (Just (27, 32, 36)) Nothing []
          p3  = SessionKey 2025 22 Qualifying
          nor = Curve (e "NOR") [0, -0.42, -0.91, -0.8] Front Nothing
          up  = Curve (e "LEC") [0, 3.5, 9.8, 14.8] Faint (Just p3)
          dn  = Curve (e "LEC") [0, -3, -6, -5] Faint (Just p3)
          near = Curve (e "LEC") [0, -0.1, -0.3, -0.2] Faint (Just p3)
      C.edgeNotes [nor, up] `shouldBe` [(True, 14.8)]
      C.edgeNotes [nor, dn, up] `shouldBe` [(False, -5), (True, 14.8)]
      C.edgeNotes [nor, near] `shouldBe` []
      C.edgeNotes [up] `shouldBe` []
      C.edgeNotes [nor, Curve (e "LEC") [0, 0.1, 0.2, 0.15] Faint (Just p3)] `shouldBe` []

  describe "rowHeightNow" $
    it "el alto de su modo si hay fronteras que nombrar; si no, o sin comparación, 0" $
      [ (m, C.rowHeightNow m (view SectorDelta AgainstReference) s) | m <- [minBound .. maxBound], s <- [C.Loaded both, C.Loaded refNoLap, C.Loading] ]
        `shouldBe` [ (m, h) | m <- [minBound .. maxBound], h <- [rowHeight m, 0, 0] ]

  describe "canvasDrawn" $ do
    it "sin trazas, el alto de la gráfica del tipo 1, haya lo que haya en la comparación" $
      [ C.canvasDrawn (view t b) (C.Loaded c) | t <- flat, b <- [AgainstReference, AgainstFastest], c <- [both, refNoLap, single] ]
        `shouldSatisfy` all (== Just chartHeight)

    it "con trazas y dos coches, el alto de sus canales" $
      [ C.canvasDrawn (view t AgainstReference) (C.Loaded both) | t <- traced ]
        `shouldBe` [ Just (tracesHeight (TraceRows (traceChannels t channelsInOrder))) | t <- traced ]

    it "con trazas: sin la vuelta de la referencia (contra ella) o con un solo coche, no hay lienzo" $
      [ (C.canvasDrawn (view t AgainstReference) (C.Loaded refNoLap), C.canvasDrawn (view t AgainstFastest) (C.Loaded single))
      | t <- traced ]
        `shouldSatisfy` all (== (Nothing, Nothing))

    it "contra el más rápido, la referencia sin vuelta no quita el lienzo" $
      [ isJust (C.canvasDrawn (view t AgainstFastest) (C.Loaded refNoLap)) | t <- traced ] `shouldSatisfy` and

    it "sin comparación, nunca" $
      [ C.canvasDrawn (view t b) s | t <- chartTypesInOrder, b <- [AgainstReference, AgainstFastest], s <- [C.Loading, C.Failed, C.NotFound, C.NoData] ]
        `shouldSatisfy` all (== Nothing)

-- | La parrilla de los selectores: por posición, en el orden en que llega.
gridSpec :: Spec
gridSpec = do
  describe "indexedGrid y carAt" $ do
    it "conserva el orden de llegada: la posición i es el coche i" $
      property $ \(Distinct ns) ->
        let g = map entryNumbered ns
         in Map.elems (C.indexedGrid g) === g .&&. map (C.carAt (C.indexedGrid g)) [0 .. length g - 1] === map (Just . deNumber) g

    it "una posición fuera de la parrilla no tiene coche" $
      property $ \(Distinct ns) (NonNegative k) ->
        C.carAt (C.indexedGrid (map entryNumbered ns)) (length ns + k) === Nothing

  describe "positionOf y positionFor" $ do
    it "positionOf es carAt al revés: cada número vuelve a su posición" $
      property $ \(Distinct ns) ->
        let idx = C.indexedGrid (map entryNumbered ns)
         in map (C.positionOf idx . T.pack . show) ns === map Just [0 .. length ns - 1]

    it "un coche que no está en la parrilla no mueve el selector; sin comparación, tampoco" $ do
      let idx = C.indexedGrid (map entryNumbered [1, 16, 44])
          shown = Just (comparisonN 0) {lcEntries = map leEntry [entryOf "16" True, entryOf "4" True]}
      [ C.positionFor (C.carOf 0) idx shown
        , C.positionFor (C.carOf 1) idx shown
        , C.positionFor (C.carOf 0) idx Nothing
        ]
        `shouldBe` [Just 1, Nothing, Nothing]

  describe "carOf" $
    it "el número del coche i de la comparación, la referencia el 0; fuera de ella, nada" $ do
      let c = (comparisonN 0) {lcEntries = map leEntry [entryOf "16" True, entryOf "4" False]}
      map (`C.carOf` c) [0, 1, 2] `shouldBe` [Just "16", Just "4", Nothing]

  describe "driverLabel" $
    it "número, acrónimo y equipo; sin equipo, sin el guion" $
      map C.driverLabel [MkDriverEntry "1" "NOR" "McLaren", MkDriverEntry "1" "NOR" ""]
        `shouldBe` ["1 · NOR — McLaren", "1 · NOR"]

-- | Números de coche distintos, como los de una parrilla.
newtype Distinct = Distinct [Int]
  deriving Show

instance Arbitrary Distinct where
  arbitrary = Distinct . nub . map getNonNegative <$> listOf arbitrary

entryNumbered :: Int -> DriverEntry
entryNumbered n = MkDriverEntry (T.pack (show n)) ("D" <> T.pack (show n)) ""

-- | Las reglas de la tarjeta con el directo.
cardSpec :: Spec
cardSpec = do
  describe "liveInput" $ do
    it "mientras se espera el retraso, nada, haya lo que haya" $
      property $ \(wait, shown) ->
        C.liveInput (Just wait) (pollWith (fromFeed raceTable <$ shownFlag shown) False False) === Nothing

    it "pasado el retraso, la fuente, la sesión y las filas de lo enseñado; sin nada enseñado, nada" $ do
      C.liveInput Nothing (pollWith (Just (fromFeed raceTable)) False False)
        `shouldBe` Just (Just Feed, liveSession raceTable, liveRows raceTable)
      C.liveInput Nothing (pollWith Nothing True False) `shouldBe` Nothing

  describe "notRunOf" $ do
    let empty = pollWith (Just (sourcedBy (Just FastF1) raceTable {liveRows = []})) False False
    it "con una sesión elegida y la tabla sin filas, sin correr; con filas o sin elegir, no" $
      [ C.notRunOf True Nothing empty
      , C.notRunOf True Nothing (pollWith (Just (fromFeed raceTable)) False False)
      , C.notRunOf False Nothing empty
      , C.notRunOf True Nothing pollIdle
      ]
        `shouldBe` [True, False, False, False]

    it "mientras se espera el retraso, nunca" $
      property $ \(chosen, wait) -> C.notRunOf chosen (Just wait) empty === False

  describe "liveFor" $
    it "solo Delta por sectores va en directo; los demás tipos pintan FastF1" $
      [ (t, C.liveFor following t) | t <- chartTypesInOrder ]
        `shouldBe` [ (t, if t == SectorDelta then following else Offline) | t <- chartTypesInOrder ]

  describe "gridFor" $ do
    it "en directo, los pilotos de las filas por número; sin directo, la parrilla de FastF1" $ do
      map deCode (C.gridFor (Just (Nothing, liveRows raceTable)) fastGrid) `shouldBe` ["NOR", "LEC"]
      C.gridFor Nothing fastGrid `shouldBe` fastGrid

  describe "liveEntriesFor" $ do
    let live = Just (liveSession raceTable, liveRows raceTable)
        rules = [Nothing, Nothing]
    it "en directo y con los dos coches, uno por coche y en su orden" $
      map (ceCar . leEntry) <$> C.liveEntriesFor live ["4", "16"] FastestLap rules
        `shouldBe` Just ["4", "16"]

    it "con tres coches, los tres en su orden; el que no está en las filas, sin vuelta" $
      fmap (map (\le -> (ceCar (leEntry le), leShown le)))
        (C.liveEntriesFor live ["16", "4", "1"] FastestLap [])
        `shouldBe` Just [("16", "sin vuelta"), ("4", "sin vuelta"), ("1", "sin vuelta")]

    it "sin directo o con menos de dos coches, nada" $
      [ C.liveEntriesFor Nothing ["4", "16"] FastestLap rules
      , C.liveEntriesFor live ["4"] FastestLap rules
      , C.liveEntriesFor live [] FastestLap rules
      ]
        `shouldBe` [Nothing, Nothing, Nothing]

  describe "keepExceptions" $ do
    it "conserva la excepción solo si el coche de esa posición no cambia" $
      C.keepExceptions ["4", "16", "1"] ["4", "44", "1"] [Just LastLap, Just LastLap, Just LastLap]
        `shouldBe` [Just LastLap, Nothing, Just LastLap]

    it "con la lista nueva más corta, se corta" $
      C.keepExceptions ["4", "16", "1"] ["4", "16"] [Just LastLap, Just LastLap, Just LastLap]
        `shouldBe` [Just LastLap, Just LastLap]

  describe "setException" $ do
    it "pone la excepción en su posición rellenando con Nothing" $
      C.setException FastestLap (2, LastLap) [] `shouldBe` [Nothing, Nothing, Just LastLap]

    it "la que coincide con la regla marcada no es excepción" $
      C.setException FastestLap (0, FastestLap) [Just LastLap] `shouldBe` [Nothing]

  describe "lapsAsked" $ do
    it "con la misma vuelta en todos, los coches pedidos y una sola; la más rápida no se dice" $ do
      C.lapsAsked Nothing FastestLap ["16", "1"] [] Nothing (Just "16,1") `shouldBe` (Nothing, Nothing)
      C.lapsAsked Nothing LastLap ["16", "1"] [Nothing, Nothing] Nothing (Just "16,1") `shouldBe` (Nothing, Just "last")
      C.lapsAsked Nothing LastLap ["16", "1"] [] (Just "16,1,3") Nothing `shouldBe` (Just "16,1,3", Just "last")

    it "con una excepción, una por coche: la de cada uno por su número y los de los grupos, la regla" $ do
      C.lapsAsked Nothing FastestLap ["16", "1"] [Nothing, Just LastLap] (Just "16,1,3") Nothing
        `shouldBe` (Just "16,1,3", Just "fastest,last,fastest")
      C.lapsAsked Nothing LastLap ["16", "1"] [Just FastestLap] (Just "1,16") Nothing
        `shouldBe` (Just "1,16", Just "last,fastest")

    it "sin coches pedidos, la excepción nombra los pintados" $
      C.lapsAsked Nothing FastestLap ["16", "1"] [Just LastLap] Nothing (Just "16,1")
        `shouldBe` (Just "16,1", Just "last,fastest")

    it "una parte, solo en una clasificación: en otra, la más rápida, o la regla si es la excepción" $ do
      C.lapsAsked Nothing (PartLap 2) ["16", "1"] [] Nothing Nothing `shouldBe` (Nothing, Nothing)
      C.lapsAsked Nothing LastLap ["16", "1"] [Just (PartLap 2)] (Just "16,1") Nothing `shouldBe` (Just "16,1", Just "last")
      let quali = Just (SessionKey 2026 21 Qualifying)
      C.lapsAsked quali (PartLap 2) ["16", "1"] [] Nothing Nothing `shouldBe` (Nothing, Just "part-2")
      C.lapsAsked quali LastLap ["16", "1"] [Just (PartLap 2)] (Just "16,1") Nothing `shouldBe` (Just "16,1", Just "part-2,last")

  describe "endedKey" $ do
    it "acabada, la elegida; sin elegir, la última del calendario que empezó, si es del mismo tipo" $ do
      C.endedKey (Just sprint) (Just 5000) season (Ended quali rows) `shouldBe` Just sprint
      C.endedKey Nothing (Just 5000) season (Ended quali rows) `shouldBe` Just q22
      C.endedKey Nothing (Just 9000) season (Ended quali rows) `shouldBe` Nothing

    it "sin calendario no se sabe cuál es; y sin acabar, ninguna" $ do
      C.endedKey Nothing (Just 5000) [] (Ended quali rows) `shouldBe` Nothing
      [ C.endedKey c (Just 5000) season card | c <- [Nothing, Just q22], card <- [Offline, Following quali rows, Frozen quali rows] ]
        `shouldBe` replicate 6 Nothing

    it "la sesión queda fija al acabar: ni la hora de después ni el calendario que llega tarde la cambian" $ do
      let race21 = Ended (Just baseSession {siName = "Race"}) rows
          since = foldl (\at (now, card) -> C.endedSince now card at) Nothing
          later = since [(1500, Following Nothing rows), (2000, race21), (9500, race21)]
      later `shouldBe` Just 2000
      C.endedKey Nothing later [] race21 `shouldBe` Nothing
      C.endedKey Nothing later season race21 `shouldBe` Just (SessionKey 2026 21 Race)
      since [(2000, race21), (8000, Following Nothing rows), (9500, race21)] `shouldBe` Just 9500
      since [(2000, race21), (3000, Offline)] `shouldBe` Nothing

    it "solo la tarjeta que enseña lo último del directo: los demás tipos no tienen sesión acabada" $
      [ t | t <- chartTypesInOrder, isJust (C.endedKey (Just q22) (Just 5000) season (C.liveFor (Ended quali rows) t)) ]
        `shouldBe` [SectorDelta]

  describe "takeover" $ do
    let ended = Ended quali rows
        from s = (comparisonN 0) {lcSession = s}
        bare part = (from (Just "2026-22-Q")) {lcEntries = [MkComparisonEntry "16" "LEC" "" part Nothing Nothing []]}
    it "acabada, pasa a FastF1 con la respuesta de esa sesión, con los pilotos del directo por número" $
      C.takeover (Just q22) ended (from (Just "2026-22-Q"))
        `shouldBe` Just (q22, C.gridFor (Just (quali, rows)) [])

    it "una respuesta de otra sesión, o que no dice de cuál es, no la mueve" $
      map (C.takeover (Just q22) ended . from) [Just "2026-21-R", Just "2026-22-R", Nothing]
        `shouldBe` replicate 3 Nothing

    it "de esa sesión y sin ninguna vuelta todavía, sigue con lo último del directo" $ do
      C.takeover (Just q22) ended (bare Nothing) `shouldBe` Nothing
      C.takeover (Just q22) ended (from (Just "2026-22-Q")) {lcEntries = []} `shouldBe` Nothing

    it "si a los elegidos solo les falta la de una parte, FastF1 ya la tiene: pasa" $
      fmap fst (C.takeover (Just q22) ended (bare (Just "Q3"))) `shouldBe` Just q22

    it "en vivo, congelada o sin directo no pasa; ni sin saber qué sesión acabó" $ do
      [ C.takeover (Just q22) card (from (Just "2026-22-Q")) | card <- [Offline, Following quali rows, Frozen quali rows] ]
        `shouldBe` replicate 3 Nothing
      C.takeover Nothing ended (from (Just "2026-22-Q")) `shouldBe` Nothing

    it "la Q2 marcada en el directo sigue marcada y es la que se pide a FastF1 al pasar" $ do
      let live = (\s -> s {siPart = Just 3}) <$> quali
      map (\(k, l) -> markedRule k l (PartLap 2)) [(Nothing, Just live), (Just q22, Nothing)]
        `shouldBe` [PartLap 2, PartLap 2]
      C.lapsAsked (Just q22) (PartLap 2) ["16", "1"] [] (Just "16,1") Nothing `shouldBe` (Just "16,1", Just "part-2")

  describe "shownState" $ do
    it "con la comparación del directo, esa, sin muestras ni avisos" $
      C.shownState (Just [entryOf "16" True]) (C.Loaded (comparisonN 100))
        `shouldBe` C.Loaded (comparisonN 0) {lcEntries = [leEntry (entryOf "16" True)]}

    it "sin directo, lo que había" $
      map (C.shownState Nothing) states `shouldBe` states

  describe "shownGap" $ do
    let withGap = C.Loaded (comparisonN 100) {lcTelemetry = Just gap}
    it "solo los tipos con trazas dicen lo que falta de la telemetría" $
      [ (t, C.shownGap t withGap) | t <- chartTypesInOrder ]
        `shouldBe` [ (t, if chartTypeTraces t then Just gap else Nothing) | t <- chartTypesInOrder ]

    it "sin comparación, nada" $
      map (C.shownGap TelemetryTraces) [C.Loading, C.Failed, C.NotFound] `shouldBe` replicate 3 Nothing

  describe "dueGap" $ do
    -- 2026-11-07T00:40:05Z es el minuto 29 900 200 desde 1970 (date -u +%s, entre 60).
    it "toca el primer minuto después de su hora, si no se pidió ya por ella" $ do
      map (C.dueGap (Just gap, Nothing)) [29900199 .. 29900202] `shouldBe` [Nothing, Nothing, Just gap, Just gap]
      C.dueGap (Just gap, Just (tgRetryAt gap)) 29900202 `shouldBe` Nothing
      C.dueGap (Just gap, Just "2026-11-07T00:30:00Z") 29900202 `shouldBe` Just gap

    it "sin nada que falte, nunca" $
      property $ \(m, done) -> C.dueGap (Nothing, fmap T.pack done) m === Nothing

  describe "noLapNote" $ do
    it "en directo, el coche del directo sin sectores lleva aviso; el que los tiene, no" $ do
      isJust (C.noLapNote (Just [entryOf "16" False, entryOf "4" True]) C.Loading "16") `shouldBe` True
      C.noLapNote (Just [entryOf "16" False, entryOf "4" True]) C.Loading "4" `shouldBe` Nothing

    it "sin directo, el de la comparación de FastF1; sin comparación, ninguno" $ do
      let fast = C.Loaded (comparisonN 0) {lcEntries = map leEntry [entryOf "16" False, entryOf "4" True]}
      map (isJust . C.noLapNote Nothing fast) ["16", "4"] `shouldBe` [True, False]
      C.noLapNote Nothing C.Loading "16" `shouldBe` Nothing
  where
    following = Following Nothing (liveRows raceTable)
    rows = liveRows raceTable
    quali = Just baseSession {siName = "Qualifying"}
    q22 = SessionKey 2026 22 Qualifying
    sprint = SessionKey 2026 22 Sprint
    season =
      [ SeasonRace 21 "Las Vegas Grand Prix" [SeasonSession (SessionKey 2026 21 Race) 1000]
      , SeasonRace 22 "Qatar Grand Prix" [SeasonSession q22 4000, SeasonSession (SessionKey 2026 22 Race) 9000] ]
    fastGrid = [MkDriverEntry "1" "VER" "Red Bull Racing", MkDriverEntry "16" "LEC" "Ferrari"]
    gap = MkTelemetryGap 0.04 "2026-11-07T00:40:05Z"
    states = [C.Loading, C.Failed, C.NotFound, C.Loaded (comparisonN 3)]

-- | Un coche de la comparación del directo, con sus sectores o sin ellos.
entryOf :: T.Text -> Bool -> LiveEntry
entryOf car sectors =
  LiveEntry (MkComparisonEntry car car "1:20.000" Nothing (if sectors then Just (26, 27, 27) else Nothing) Nothing []) "1:20.000"

liveTimingSpec :: Spec
liveTimingSpec = describe "Widgets.LiveTiming.Helper.liveStateOf" $ do
  it "sin respuesta todavía, Loading" $
    LT.liveStateOf False pollIdle `shouldBe` LT.Loading

  it "un fallo sin nada que enseñar es Failed" $
    LT.liveStateOf False (pollWith Nothing True False) `shouldBe` LT.Failed

  it "un fallo con la tabla en pantalla la conserva" $
    rowsOf (LT.liveStateOf False (pollWith (Just (fromFeed raceTable)) True False))
      `shouldBe` Just (liveRows raceTable)

  it "un 404 sin nada que enseñar es NotFound; con la tabla en pantalla, la conserva" $ do
    LT.liveStateOf True (notFound (pollWith Nothing True False)) `shouldBe` LT.NotFound
    rowsOf (LT.liveStateOf True (notFound (pollWith (Just (sourcedBy (Just FastF1) raceTable)) True False)))
      `shouldBe` Just (liveRows raceTable)

  it "una tabla que llega sin filas se enseña vacía, no como cargando" $
    rowsOf (LT.liveStateOf False (pollWith (Just (fromFeed raceTable {liveRows = []})) False False))
      `shouldBe` Just []

  it "con una sesión elegida, sin filas es NotRun; con filas, la tabla" $ do
    LT.liveStateOf True (pollWith (Just (sourcedBy (Just FastF1) raceTable {liveRows = []})) False False)
      `shouldBe` LT.NotRun
    rowsOf (LT.liveStateOf True (pollWith (Just (sourcedBy (Just FastF1) raceTable)) False False))
      `shouldBe` Just (liveRows raceTable)

  it "una petición en vuelo no cambia lo que se enseña" $
    property $ \(shown, failed) ->
      let p = pollWith (fromFeed raceTable <$ shownFlag shown) failed
       in LT.liveStateOf False (p True) === LT.liveStateOf False (p False)

  it "liveViewOf: con diferido, la espera; un 404 sin nada se dice al momento" $ do
    LT.liveViewOf True 41 (Just 41) (pollWith Nothing False False) `shouldBe` LT.Waiting "En espera · diferido 0:41 · empieza en 41 s"
    LT.liveViewOf True 41 (Just 41) (notFound (pollWith Nothing True False)) `shouldBe` LT.NotFound
    LT.liveViewOf True 41 Nothing (pollWith Nothing True False) `shouldBe` LT.Failed

  it "liveViewOf: con diferido, un fallo sin nada llegado se dice al momento; con algo, la espera" $ do
    LT.liveViewOf False 41 (Just 41) (pollWith Nothing True False) `shouldBe` LT.Failed
    LT.liveViewOf False 41 (Just 41) (pollWith Nothing True True) `shouldBe` LT.Failed
    LT.liveViewOf False 41 (Just 20) (pollWith (Just (fromFeed raceTable)) True False)
      `shouldBe` LT.Waiting "En espera · diferido 0:41 · empieza en 20 s"

  it "hasTable: solo con la tabla, también sin filas" $ do
    map LT.hasTable [LT.Loading, LT.Failed, LT.NotRun, LT.NotFound, LT.Waiting "Diferido: 0:30"]
      `shouldBe` [False, False, False, False, False]
    LT.hasTable (LT.Loaded [] [] []) `shouldBe` True
    LT.hasTable (LT.liveStateOf False (pollWith (Just (fromFeed raceTable)) False False)) `shouldBe` True

tyreStrategySpec :: Spec
tyreStrategySpec = describe "Widgets.TyreStrategy.Helper.tyreStateOf" $ do
  it "sin respuesta todavía, Loading; un fallo sin nada, Failed" $ do
    TS.tyreStateOf False pollIdle `shouldBe` TS.Loading
    TS.tyreStateOf False (pollWith Nothing True False) `shouldBe` TS.Failed

  it "una tabla del feed se enseña con sus juegos" $
    setsOf (TS.tyreStateOf False (pollWith (Just (fromFeed raceTable)) False False))
      `shouldBe` Just (setRows raceTable)

  it "una tabla de otra fuente, o sin fuente, no tiene stints" $
    mapM_ (\src -> TS.tyreStateOf False (pollWith (Just (sourcedBy src raceTable)) False False)
                     `shouldBe` TS.NoStints)
          [Just FastF1, Nothing]

  it "con una sesión elegida, los juegos de cualquier fuente; sin filas, NotRun" $ do
    setsOf (TS.tyreStateOf True (pollWith (Just (sourcedBy (Just FastF1) raceTable)) False False))
      `shouldBe` Just (setRows raceTable)
    TS.tyreStateOf True (pollWith (Just (sourcedBy (Just FastF1) raceTable {liveRows = []})) False False)
      `shouldBe` TS.NotRun

  it "tyreViewOf: con diferido, la espera; un 404 sin nada se dice al momento" $ do
    TS.tyreViewOf True 41 (Just 41) (pollWith Nothing False False) `shouldBe` TS.Waiting "En espera · diferido 0:41 · empieza en 41 s"
    TS.tyreViewOf True 41 (Just 41) (notFound (pollWith Nothing True False)) `shouldBe` TS.NotFound

  it "tyreViewOf: con diferido, un fallo sin nada llegado se dice al momento; con algo, la espera" $ do
    TS.tyreViewOf False 41 (Just 41) (pollWith Nothing True False) `shouldBe` TS.Failed
    TS.tyreViewOf False 41 (Just 41) (pollWith Nothing True True) `shouldBe` TS.Failed
    TS.tyreViewOf False 41 (Just 20) (pollWith (Just (fromFeed raceTable)) True False)
      `shouldBe` TS.Waiting "En espera · diferido 0:41 · empieza en 20 s"

  it "un fallo con la tabla del feed en pantalla la conserva" $
    setsOf (TS.tyreStateOf False (pollWith (Just (fromFeed raceTable)) True False))
      `shouldBe` Just (setRows raceTable)

  it "un 404 sin nada que enseñar es NotFound; con la tabla en pantalla, la conserva" $ do
    TS.tyreStateOf True (notFound (pollWith Nothing True False)) `shouldBe` TS.NotFound
    setsOf (TS.tyreStateOf True (notFound (pollWith (Just (sourcedBy (Just FastF1) raceTable)) True False)))
      `shouldBe` Just (setRows raceTable)

  it "una petición en vuelo no cambia lo que se enseña" $
    property $ \(shown, failed) ->
      let p = pollWith (fromFeed raceTable <$ shownFlag shown) failed
       in TS.tyreStateOf False (p True) === TS.tyreStateOf False (p False)

raceControlSpec :: Spec
raceControlSpec = describe "Widgets.RaceControl.Helper" $ do
  let msg at text = RaceControl at "Other" text "" "Track" Nothing "" Nothing "" ""
      sector at   = (msg at "YELLOW IN TRACK SECTOR 4") {rcCategory = "Flag", rcFlag = "YELLOW", rcSector = Just 4}
      every       = Set.fromList [minBound .. maxBound]

  it "raceControlViewOf: sin nada llegado, Loading; un fallo sin nada, Broken" $ do
    RC.raceControlViewOf every Nothing Nothing F.Pending `shouldBe` RC.Loading
    RC.raceControlViewOf every Nothing Nothing F.Failed `shouldBe` RC.Broken

  it "raceControlViewOf: ninguno en la sesión es NoMessages" $
    RC.raceControlViewOf every Nothing Nothing (F.Got []) `shouldBe` RC.NoMessages

  it "raceControlViewOf: sin aviso de espera y avisos tras el corte, Waiting con lo que falta" $ do
    RC.raceControlViewOf every (Just 100) Nothing (F.Got [msg 123 "A"])
      `shouldBe` RC.Waiting (noticesHeldLabel 23)
    RC.raceControlViewOf every (Just 100) (Just "En espera") (F.Got [msg 123 "A"])
      `shouldBe` RC.Waiting "En espera"

  it "raceControlViewOf: los hay pero ninguno de los tipos elegidos es AllHidden, no NoMessages" $
    RC.raceControlViewOf (Set.fromList [KindRace]) Nothing Nothing (F.Got [sector 10])
      `shouldBe` RC.AllHidden

  it "raceControlViewOf: lo más nuevo arriba, hasta el corte incluido" $
    RC.raceControlViewOf every (Just 20) Nothing (F.Got [msg 10 "A", msg 30 "C", msg 20 "B"])
      `shouldBe` RC.Messages [msg 20 "B", msg 10 "A"]

  it "raceControlViewOf: con aviso de espera y nada hasta el corte, Waiting" $
    RC.raceControlViewOf every (Just 100) (Just "En espera") (F.Got [])
      `shouldBe` RC.Waiting "En espera"

  it "raceControlViewOf: con aviso de espera pero avisos hasta el corte, se enseñan" $
    RC.raceControlViewOf every (Just 100) (Just "En espera") (F.Got [msg 90 "A"])
      `shouldBe` RC.Messages [msg 90 "A"]

  it "raceControlViewOf: con aviso de espera y sin llegar nada, Loading" $
    RC.raceControlViewOf every (Just 100) (Just "En espera") F.Pending `shouldBe` RC.Loading

  it "raceControlViewOf: sin aviso de espera y nada, NoMessages" $
    RC.raceControlViewOf every (Just 100) Nothing (F.Got []) `shouldBe` RC.NoMessages

radioSpec :: Spec
radioSpec = describe "Widgets.Radio.Helper" $ do
  let lec  = emptyLiveRow { ltCar = "16", ltDriver = "LEC", ltTeam = "Ferrari" }
      cars = RA.carDrivers [lec, emptyLiveRow { ltDriver = "SIN" }]
      msg at car = RadioMessage at car ("https://x/" <> car <> ".mp3")

  it "carDrivers: por número de coche, y las filas sin número no cuentan" $
    cars `shouldBe` Map.fromList [("16", ("LEC", "Ferrari"))]

  it "radioViewOf: sin nada llegado, Loading; un fallo sin nada, Broken" $ do
    RA.radioViewOf cars Nothing Nothing F.Pending `shouldBe` RA.Loading
    RA.radioViewOf cars Nothing Nothing F.Failed `shouldBe` RA.Broken

  it "radioViewOf: ninguna en la sesión es NoMessages" $ do
    RA.radioViewOf cars Nothing Nothing (F.Got []) `shouldBe` RA.NoMessages
    RA.radioViewOf cars (Just 100) Nothing (F.Got []) `shouldBe` RA.NoMessages

  it "radioViewOf: con aviso de espera y ninguna hasta el corte, Waiting con ese aviso" $ do
    RA.radioViewOf cars (Just 100) (Just "En espera") (F.Got []) `shouldBe` RA.Waiting "En espera"
    RA.radioViewOf cars (Just 100) (Just "En espera") (F.Got [msg 123 "16"])
      `shouldBe` RA.Waiting "En espera"

  it "radioViewOf: con radios hasta el corte se enseñan, aunque haya aviso de espera" $
    RA.radioViewOf cars (Just 100) (Just "En espera") (F.Got [msg 90 "16"])
      `shouldBe` RA.Messages [RA.RadioRow 90 "LEC" "Ferrari" "https://x/16.mp3"]

  it "radioViewOf: con Pending y aviso de espera, Loading" $
    RA.radioViewOf cars (Just 100) (Just "En espera") F.Pending `shouldBe` RA.Loading

  it "radioViewOf: sin aviso de espera y radios tras el corte, Waiting con lo que falta" $
    RA.radioViewOf cars (Just 100) Nothing (F.Got [msg 123 "16"])
      `shouldBe` RA.Waiting (radioHeldLabel 23)

  it "radioViewOf: lo más nuevo arriba, hasta el corte incluido, con el piloto y el equipo de la tabla" $
    RA.radioViewOf cars (Just 20) Nothing (F.Got [msg 10 "16", msg 30 "16", msg 20 "16"])
      `shouldBe` RA.Messages [ RA.RadioRow 20 "LEC" "Ferrari" "https://x/16.mp3"
                             , RA.RadioRow 10 "LEC" "Ferrari" "https://x/16.mp3" ]

  it "radioViewOf: un coche que la tabla no trae sale con su número y sin equipo" $
    RA.radioViewOf cars Nothing Nothing (F.Got [msg 10 "99"])
      `shouldBe` RA.Messages [RA.RadioRow 10 "99" "" "https://x/99.mp3"]

fetchedSpec :: Spec
fetchedSpec = describe "Widgets.Fetched.Helper" $ do
  it "fetchStep: otra sesión vuelve a Pending; un fallo con algo llegado lo conserva" $ do
    F.fetchStep F.Restart (F.Got [1 :: Int]) `shouldBe` F.Pending
    F.fetchStep (F.Arrived Nothing) (F.Got [1 :: Int]) `shouldBe` F.Got [1]
    F.fetchStep (F.Arrived Nothing) (F.Pending :: F.Fetched [Int]) `shouldBe` F.Failed
    F.fetchStep (F.Arrived (Just [])) (F.Got [1 :: Int]) `shouldBe` F.Got []

  it "delayCutoff: sin retraso no corta; con él, la hora menos el retraso" $ do
    F.delayCutoff 0 1000 `shouldBe` Nothing
    F.delayCutoff 41 1000 `shouldBe` Just 959

  it "heldFor: lo que falta para que el corte alcance el primer instante que lo pasa" $ do
    F.heldFor Nothing [5] `shouldBe` Nothing
    F.heldFor (Just 100) [] `shouldBe` Nothing
    F.heldFor (Just 100) [90] `shouldBe` Nothing
    F.heldFor (Just 100) [130, 123] `shouldBe` Just 23
    F.heldFor (Just 100) [100] `shouldBe` Nothing

  it "sessionLabel: el gran premio y la sesión; sin sesión, nada" $
    F.sessionLabel Nothing `shouldBe` ""

weatherSpec :: Spec
weatherSpec = describe "Widgets.Weather.Helper" $ do
  let reading = WeatherReading (Just 24) (Just 30) (Just 40) (Just 1000) (Just 1) (Just 90) (Just False)
      at t    = Weather {weAt = t, weReading = reading}
      temperature = Plot "Temperatura" "°C" [GaugeAir, GaugeTrack]
      humidity    = Plot "Humedad" "%" [GaugeHumidity]

  it "weatherViewOf: sin nada llegado, Loading; un fallo sin nada, Broken" $ do
    W.weatherViewOf Nothing Nothing F.Pending `shouldBe` W.Loading
    W.weatherViewOf Nothing Nothing F.Failed `shouldBe` W.Broken

  it "weatherViewOf: ninguna en la sesión, o sin corte, es NoReadings" $ do
    W.weatherViewOf Nothing Nothing (F.Got []) `shouldBe` W.NoReadings
    W.weatherViewOf Nothing Nothing (F.Got [at 10]) `shouldBe` W.Readings [at 10 `withTrack` Just 30]

  it "weatherViewOf: sin aviso de espera y lecturas tras el corte, Waiting con lo que falta" $ do
    W.weatherViewOf (Just 100) Nothing (F.Got [at 123]) `shouldBe` W.Waiting (readingsHeldLabel 23)
    W.weatherViewOf (Just 100) (Just "En espera") (F.Got [at 123]) `shouldBe` W.Waiting "En espera"

  it "weatherViewOf: con aviso de espera y nada hasta el corte, Waiting" $
    W.weatherViewOf (Just 100) (Just "En espera") (F.Got []) `shouldBe` W.Waiting "En espera"

  it "weatherViewOf: con aviso de espera pero lecturas hasta el corte, se enseñan" $
    W.weatherViewOf (Just 100) (Just "En espera") (F.Got [at 90])
      `shouldBe` W.Readings [at 90 `withTrack` Just 30]

  it "weatherViewOf: con aviso de espera y sin llegar nada, Loading" $
    W.weatherViewOf (Just 100) (Just "En espera") F.Pending `shouldBe` W.Loading

  it "weatherViewOf: sin aviso de espera y nada, NoReadings" $
    W.weatherViewOf (Just 100) Nothing (F.Got []) `shouldBe` W.NoReadings

  it "weatherViewOf: hasta el corte incluido, de la más vieja a la más nueva y sin las falsas" $
    W.weatherViewOf (Just 30) Nothing (F.Got [at 40, at 30, (at 10) {weReading = reading {wrTrackTemp = Just 0}}, at 20])
      `shouldBe` W.Readings [(at 10) {weReading = reading {wrTrackTemp = Just 0}}, at 20 `withTrack` Nothing, at 30 `withTrack` Just 30]

  it "readingsOf: las que se enseñan; cargando, con fallo o sin ninguna, nada" $ do
    W.readingsOf (W.Readings [at 10, at 20]) `shouldBe` [at 10, at 20]
    map W.readingsOf [W.Loading, W.Broken, W.NoReadings, W.Waiting "En espera"] `shouldBe` [[], [], [], []]

  it "newestAt: la hora más nueva que llegó; sin ninguna, nada" $ do
    W.newestAt (F.Got [at 20, at 40, at 30]) `shouldBe` Just 40
    W.newestAt (F.Got []) `shouldBe` Nothing
    W.newestAt F.Pending `shouldBe` Nothing

  it "timeSpan: la primera y la última hora" $ do
    W.timeSpan [at 20, at 40, at 30] `shouldBe` (20, 40)
    W.timeSpan [] `shouldBe` (0, 0)

  it "plotHeight: 120 la temperatura, 64 las demás" $
    map W.plotHeight plots `shouldBe` [120, 64, 64, 64]

  it "xAt: la primera hora tras el margen izquierdo, la última antes del derecho; con una sola, a la izquierda" $ do
    W.xAt 164 (0, 100) 0 `shouldBe` W.padLeft
    W.xAt 164 (0, 100) 100 `shouldBe` 164 - W.padRight
    W.xAt 164 (0, 100) 50 `shouldBe` 104
    W.xAt 164 (5, 5) 5 `shouldBe` W.padLeft

  it "xAt: dentro de los márgenes y creciente con la hora" $ property $ \(Positive a, Positive b) ->
    let ts = [0, a, a + b]
        xs = map (W.xAt 500 (0, a + b)) ts
    in and (zipWith (<=) xs (drop 1 xs)) && all (\x -> x >= W.padLeft && x <= 500 - W.padRight) xs

  it "yAt: el alto del rango a 8 px de arriba, el bajo a 8 px de abajo" $ do
    W.yAt 64 (10, 20) 20 `shouldBe` 8
    W.yAt 64 (10, 20) 10 `shouldBe` 56
    W.yAt 64 (10, 20) 15 `shouldBe` 32

  it "linePoints: en escalón, en px de la caja" $
    W.linePoints (164, 116) (0, 100) (10, 20) [(0, 10), (100, 20)]
      `shouldBe` "54.0,108.0 154.0,108.0 154.0,8.0"

  it "lineLabel: el nombre en la de varias líneas, la unidad en la de una; con un decimal" $ do
    W.lineLabel temperature GaugeAir 23.84 `shouldBe` "Aire 23.8"
    W.lineLabel humidity GaugeHumidity 39.5 `shouldBe` "% 39.5"

  it "rangeLabel: la cifra sin decimales y su unidad" $
    W.rangeLabel "°C" 51.2 `shouldBe` "51 °C"

  it "axisTicks: cinco horas repartidas; con una sola hora, una" $ do
    W.axisTicks (0, 400) `shouldBe` [0, 100, 200, 300, 400]
    W.axisTicks (5, 5) `shouldBe` [5]

  it "tickAnchor: la última hora termina el texto; el resto, centrado" $ do
    W.tickAnchor (0, 400) 400 `shouldBe` "end"
    W.tickAnchor (0, 400) 0 `shouldBe` "middle"
    W.tickAnchor (0, 400) 200 `shouldBe` "middle"
    W.tickAnchor (5, 5) 5 `shouldBe` "middle"

  it "tickLabel: HH:MM con el desfase" $ do
    W.tickLabel 0 3600 `shouldBe` "01:00"
    W.tickLabel (-21600) 0 `shouldBe` "18:00"

  it "weatherMode: el primero que quepa, de más a menos" $ do
    let ps = plots
    W.weatherMode (1800, 1000) 6 ps `shouldBe` W.Stacked
    W.weatherMode (900, 300) 6 ps `shouldBe` W.Columns 4 4
    W.weatherMode (450, 300) 6 ps `shouldBe` W.Columns 2 4
    W.weatherMode (450, 220) 6 ps `shouldBe` W.Columns 2 2
    W.hiddenPlots (W.weatherMode (450, 220) 6 ps) ps `shouldBe` drop 2 ps
    W.weatherMode (450, 180) 6 ps `shouldBe` W.Columns 2 2
    W.weatherMode (200, 140) 6 ps `shouldBe` W.OneAtATime 70
    W.weatherMode (200, 100) 6 ps `shouldBe` W.FiguresOnly
    W.hiddenPlots (W.weatherMode (200, 100) 6 ps) ps `shouldBe` ps
    W.weatherMode (200, 100) 6 [] `shouldBe` W.FiguresOnly

  it "notFitNotice: nombra las que no caben" $ do
    let [temp, hum, pres, wind] = plots
    W.notFitNotice [] `shouldBe` Nothing
    W.notFitNotice [pres, wind] `shouldBe` Just "Presión y Viento no caben: agranda la tarjeta"
    W.notFitNotice [wind] `shouldBe` Just "Viento no cabe: agranda la tarjeta"
    W.notFitNotice [hum, pres, wind] `shouldBe` Just "Humedad, Presión y Viento no caben: agranda la tarjeta"
    W.notFitNotice [temp, hum] `shouldBe` Just "Temperatura y Humedad no caben: agranda la tarjeta"

  it "weatherMode: nunca Columns sin columnas ni sin gráficas, y lo oculto completa lo enseñado" $
    property $ forAll (choose (100, 2000)) $ \w -> forAll (choose (100, 2000)) $ \h ->
      forAll (choose (1, 4)) $ \k -> do
        let ps = take k plots
            m  = W.weatherMode (w, h) 6 ps
            hidden = W.hiddenPlots m ps
            shown  = take (length ps - length hidden) ps
        counterexample (show m) $
          (case m of
             W.Columns c n -> c >= 1 && n >= 1
             _             -> True)
            && shown ++ hidden == ps

  it "weatherMode: más alto con el mismo ancho nunca enseña menos gráficas" $
    property $ forAll (choose (100, 2000)) $ \w -> forAll (choose (100, 1999)) $ \h ->
      forAll (choose (1, 4)) $ \k -> forAll (choose (1, 50)) $ \d -> do
        let ps = take k plots
            rank m = case m of
              W.FiguresOnly  -> 0 :: Int
              W.OneAtATime _ -> 1
              W.Columns _ j  -> 1 + j
              W.Stacked      -> 100
        counterexample (show (W.weatherMode (w, h) 6 ps, W.weatherMode (w, h + d) 6 ps)) $
          rank (W.weatherMode (w, h) 6 ps) <= rank (W.weatherMode (w, h + d) 6 ps)

  it "plotCaption: título y la última cifra de cada línea" $ do
    W.plotCaption temperature [(GaugeAir, 24.6), (GaugeTrack, 28)] `shouldBe` "Temperatura Aire 24.6 · Pista 28.0"
    W.plotCaption humidity [(GaugeHumidity, 58.3)] `shouldBe` "Humedad % 58.3"

  it "spanLabels: inicio y fin del eje" $
    W.spanLabels 0 (9 * 3600 + 6 * 60, 11 * 3600 + 30 * 60) `shouldBe` ("09:06", "11:30")
  where
    withTrack w x = w {weReading = (weReading w) {wrTrackTemp = x}}

liveSpec :: Spec
liveSpec = describe "Widgets.Live.Helper" $ do
  describe "sessionOf" $ do
    it "sin respuesta todavía no hay sesión" $
      sessionOf pollIdle `shouldBe` Nothing

    it "una tabla que no nombra su sesión se ve igual que no tener nada" $
      sessionOf (pollWith (Just (fromFeed raceTable {liveSession = Nothing})) False False)
        `shouldBe` Nothing

    it "la sesión de la tabla en pantalla, aunque la última recarga fallara" $
      sessionOf (pollWith (Just (fromFeed raceTable)) True False)
        `shouldBe` Just (sessionIn SessionStarted)

  describe "stateOf" $ do
    it "una sesión sin estado no tiene estado" $
      stateOf (pollWith (Just (fromFeed raceTable {liveSession = Just baseSession})) False False)
        `shouldBe` Nothing

    it "el estado de la sesión, con su procedencia" $
      stateOf (pollWith (Just (fromFeed raceTable)) False False)
        `shouldBe` Just (StateReading SessionStarted Heard)

  describe "indicatorOf" $ do
    it "rueda con la sesión en marcha" $
      runningFinalised (indicatorIn (Just SessionStarted)) `shouldBe` (True, False)

    it "con bandera roja o a cuadros no rueda" $ do
      runningFinalised (indicatorIn (Just SessionRedFlag)) `shouldBe` (False, False)
      runningFinalised (indicatorIn (Just SessionChequered)) `shouldBe` (False, False)

    it "finalizada, sin rodar" $
      runningFinalised (indicatorIn (Just SessionFinalised)) `shouldBe` (False, True)

    it "sin estado de sesión, ni rueda ni está finalizada" $
      runningFinalised (indicatorIn Nothing) `shouldBe` (False, False)

    it "un fallo con la tabla en pantalla sigue enseñándola y avisa del fallo" $ do
      let i = indicatorOf False (pollWith (Just (fromFeed raceTable)) True False)
      (indShown i, indFailed i) `shouldBe` (True, True)

    it "una sesión elegida ya corrida: con filas y sin rodar" $ do
      let finished = Just (fromFeed raceTable {liveSession = Just (sessionIn SessionFinalised)})
      indPast (indicatorOf True (pollWith finished False False)) `shouldBe` True
      indPast (indicatorOf False (pollWith finished False False)) `shouldBe` False

    it "sin filas (aún sin correr), rodando o sin nada en pantalla, no" $ do
      let shown t = pollWith (Just (fromFeed t)) False False
      indPast (indicatorOf True (shown raceTable {liveRows = []})) `shouldBe` False
      indPast (indicatorOf True (shown raceTable {liveSession = Just (sessionIn SessionStarted)})) `shouldBe` False
      indPast (indicatorOf True (pollWith Nothing False False)) `shouldBe` False

  describe "missingTitle" $ do
    it "con sesión elegida, un 404 y nada enseñado, el aviso con su clave" $
      missingTitle (readSessionKey "2026-30-r") (notFound (pollWith Nothing True False))
        `shouldBe` "Sesión no encontrada: 2026-30-R"

    it "vacío con la tabla en pantalla, sin 404 o sin sesión elegida" $ do
      missingTitle (readSessionKey "2026-30-R") (notFound (pollWith (Just (fromFeed raceTable)) True False))
        `shouldBe` ""
      missingTitle (readSessionKey "2026-30-R") (pollWith Nothing True False) `shouldBe` ""
      missingTitle Nothing (notFound (pollWith Nothing True False)) `shouldBe` ""

  describe "liveAside" $ do
    let chosen = readSessionKey "2026-20-R"
    it "con sesión elegida y el directo en carrera: gran premio, sesión y vuelta" $
      liveAside chosen (liveWith (sessionIn SessionStarted) {siLaps = Just (LapProgress 30 50)})
        `shouldBe` Just "Spanish Grand Prix · Race · vuelta 30/50"

    it "fuera de carrera, sin vuelta" $
      liveAside chosen (liveWith (sessionIn SessionStarted) {siName = "Qualifying"})
        `shouldBe` Just "Spanish Grand Prix · Qualifying"

    it "con bandera roja o a cuadros sigue avisando" $
      map (liveAside chosen . liveWith . sessionIn) [SessionRedFlag, SessionChequered]
        `shouldBe` replicate 2 (Just "Spanish Grand Prix · Race")

    it "nada sin sesión elegida, sin directo, por empezar, finalizada o sin estado" $
      [ liveAside Nothing (liveWith (sessionIn SessionStarted))
      , liveAside chosen pollIdle
      , liveAside chosen (liveWith (sessionIn SessionInactive))
      , liveAside chosen (liveWith (sessionIn SessionFinalised))
      , liveAside chosen (liveWith baseSession)
      ] `shouldBe` replicate 5 Nothing

-- | Comparaciones de un coche distintas entre sí, por el número de muestras.
comparisonN :: Int -> LapComparison
comparisonN n =
  MkLapComparison {lcEntries = [MkComparisonEntry "16" "LEC" "1:35.000" Nothing (Just (27, 32, 36)) Nothing []], lcSamples = n, lcNotice = "", lcTelemetry = Nothing, lcCut = Nothing, lcSession = Nothing}

-- | Lo que 'C.step' tiene que dejar tras la serie: la última buena; 'C.Failed' si hubo
-- respuestas y ninguna buena; 'C.Loading' si no hubo ninguna.
stepsFrom :: [Maybe Int] -> Property
stepsFrom rs = foldl (flip C.step) C.Loading (map (maybe NotFetched (Got . comparisonN)) rs) === expected
  where
    expected = case [n | Just n <- rs] of
      [] | null rs   -> C.Loading
         | otherwise -> C.Failed
      ns             -> C.Loaded (comparisonN (last ns))

-- | El refresco con lo que se enseña, si la última falló y si hay una en vuelo.
pollWith :: Maybe (Sourced LiveTable) -> Bool -> Bool -> Poll (Sourced LiveTable)
pollWith shown failed inFlight =
  pollIdle {pollShown = shown, pollLastFailed = failed, pollInFlight = inFlight}

-- | El directo enseñando la carrera con esa sesión.
liveWith :: SessionInfo -> Poll (Sourced LiveTable)
liveWith s = pollWith (Just (fromFeed raceTable {liveSession = Just s})) False False

-- | El refresco tras un @404@ sin respuesta buena después.
notFound :: Poll a -> Poll a
notFound p = p {pollNotFound = True}

shownFlag :: Bool -> Maybe ()
shownFlag b = if b then Just () else Nothing

fromFeed :: LiveTable -> Sourced LiveTable
fromFeed = sourcedBy (Just Feed)

sourcedBy :: Maybe Source -> LiveTable -> Sourced LiveTable
sourcedBy src t =
  Sourced {srcOrigin = Nothing, srcSource = src, srcFetchedAt = Nothing, srcValue = t}

-- | Una carrera en marcha con dos coches.
raceTable :: LiveTable
raceTable =
  LiveTable
    { liveSession = Just (sessionIn SessionStarted)
    , liveRows    = [ emptyLiveRow {ltPosition = 1, ltCar = "16", ltDriver = "LEC"}
                    , emptyLiveRow {ltPosition = 2, ltCar = "4", ltDriver = "NOR"} ]
    , liveStints  = []
    , liveNext    = NextUnknown
    , liveEndedAgo = Nothing
    }

-- | Una carrera sin estado ni nada más que su nombre: de ella salen las demás.
baseSession :: SessionInfo
baseSession =
  SessionInfo
    { siType       = "Race"
    , siName       = "Race"
    , siMeeting    = "Spanish Grand Prix"
    , siCircuit    = Nothing
    , siGmtOffset  = Nothing
    , siState      = Nothing
    , siLaps       = Nothing
    , siClock      = Nothing
    , siPart       = Nothing
    , siTrack      = Nothing
    , siCountdown  = Nothing
    , siStart      = Nothing
    , siEntries    = []
    , siCutOffTime = Nothing
    }

sessionIn :: SessionState -> SessionInfo
sessionIn st = baseSession {siState = Just (StateReading st Heard)}

indicatorIn :: Maybe SessionState -> Indicator
indicatorIn st =
  indicatorOf False (pollWith (Just (fromFeed raceTable {liveSession = Just session})) False False)
  where
    session = baseSession {siState = (`StateReading` Heard) <$> st}

runningFinalised :: Indicator -> (Bool, Bool)
runningFinalised i = (indRunning i, indFinalised i)

rowsOf :: LT.LiveState -> Maybe [LiveTimingRow]
rowsOf (LT.Loaded rows _ _) = Just rows
rowsOf _                    = Nothing

setsOf :: TS.TyreState -> Maybe [SetRow]
setsOf (TS.Loaded _ rows) = Just rows
setsOf _                  = Nothing
