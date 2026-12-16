-- | Invariantes de la lógica pura de las áreas Historical
-- ('Handler.Historical.Helper'), Comparison ('Handler.Comparison.Helper', con la
-- resolución de parámetros), Drivers (ídem), Live
-- ('Handler.Live.Helper' y las cabeceras de procedencia de 'Handler.Live') y los
-- tipos crudos compartidos de OpenF1 ('Handler.OpenF1.Helper'). Con el último no
-- queda ninguna función pura del backend sin cubrir.
--
-- TyreStrategy es la primera área que se prueba __contra dos respuestas a la vez__,
-- porque su función pura cruza @/stints@ con @/drivers@; `assembleRows` sube esa
-- escalera a cinco, y de ahí que los helpers de la suite crezcan en número de
-- fixtures y no en número de formas.
--
-- Un caso no encaja en ese reparto y es deliberado: la __coherencia entre los
-- dummies__ de Drivers y Comparison. No prueba una función sino un acuerdo entre
-- dos áreas —que la parrilla de respaldo contenga los coches que la comparación
-- de respaldo pinta—, y sin él nada impide que un cambio en un dummy deje al
-- widget de mañana enseñando una lista que no contiene lo que está dibujando.
--
-- Cubre además __cinco__ módulos de @common@ que no son del backend, y por la misma
-- razón: viven allí precisamente para que esta suite los alcance, ya que el
-- paquete @frontend@ no tiene ninguna (2026-08-04).
--
-- * 'Common.Chart' — el escalado del gráfico de comparación.
-- * 'Common.Format' — el formateo de cifras de las tablas de Historical
--   (2026-08-26). Tercero por la misma puerta, y el que más
--   claramente es presentación: sin esta suite, que una celda no muestre
--   @\"1.0e-2\"@ estaría solo revisado a ojo.
-- * 'Common.Route.driversParam' — la validación de los números de coche que el
--   widget de comparación teclea (2026-08-05). Es lógica de
--   __widget__ probada aquí: sin esto, lo único que impide mandar un acrónimo a
--   un endpoint que lo absorbe en silencio estaría solo revisado a ojo.
-- * 'Common.Layout' — la aritmética del lienzo y la traducción del rectángulo a
--   CSS (2026-09-07), más los rectángulos de los layouts fijos
--   ('Common.FixedLayouts').
-- * 'Common.Origin' — la procedencia del dato que viaja en cabecera
--   (2026-09-06). Quinto por la misma puerta, y el más
--   claramente repartido entre los dos extremos: el backend escribe la etiqueta y
--   el widget la lee, así que el ida y vuelta solo se puede probar donde los dos
--   lados están a la vez, que es aquí.
--
-- Los fixtures son recortes reales de la respuesta de cada servicio en
-- 'ByteString' y se decodifican con 'eitherDecodeStrict', así que cada caso
-- ejercita __el 'FromJSON' y la función de ensamblado juntos__: los dos son la
-- unidad que el @Context@ del área consume, y separarlos dejaría sin cubrir
-- precisamente los campos opcionales, que viven en el decode.
module Main (main) where

import           App                         (EndMemory (..), Env (..), PastPending (..),
                                              ScheduledSession (..),
                                              WeatherHistory (..),
                                              emptyEndMemory, emptySectorMemory,
                                              emptyWeatherHistory, mkEnv)
import           Auto.Context                (pieceProcess)
import qualified Auto.Helper                 as Auto
import           Common.Account              (Foot (..), Notice (..),
                                              Stamp (..), accountFoot,
                                              accountNotice, cardNotice,
                                              cutNotice, cutSentence,
                                              localStamp, noLapsNotice,
                                              retryDue)
import           Common.Blend                (Blend (..), Mark (..), Overlay (..),
                                              blendFromKey, blendKey, blendOnOpen,
                                              blendOverlay, blendStoreKey,
                                              blendsInOrder, dashLength,
                                              defaultBlend, lineWidth, markPeriod,
                                              pointsAlong, pointsAttr, toPixels)
import           Common.Carry                (Board (..), Carry (..), Grip (..),
                                              Hand (..), Held (..), Scene (..),
                                              blockRect, boardOf, heldStyle,
                                              magnetDivisions, scene, stepBoard)
import           Common.Chart                (SectorPace (..), SectorSpan (..),
                                              axisPoints, axisPointsAmong,
                                              axisPolyline, axisRange,
                                              axisTicks, axisZeroY,
                                              chartHeight, chartPad, chartWidth,
                                              deltaPoints, deltaPolyline,
                                              deltaRange, frontierCells,
                                              frontierCellsAt, sectorPace,
                                              sectorSpans, zeroLineY)
import           Common.Columns              (ConstructorColumn (..),
                                              DriverColumn (..),
                                              LiveColumn (..), SectorColour (..),
                                              canClose, columnsFromSaved,
                                              liveColumnClass, liveColumnKey,
                                              liveColumnLabel,
                                              liveColumnsFromSaved,
                                              liveColumnsInOrder,
                                              liveColumnsToSaved, menuColumns,
                                              moveTo, sectorCell, sectorClass,
                                              shownColumns, stepDown, stepUp,
                                              toggleColumn)
import           Common.Comparison           (Axis (..), Baseline (..),
                                              Curve (..), Layer (..), curveKey,
                                              curvesOf, curvesWith, axisValues,
                                              ChartType (..), LapChoice (..),
                                              LapGeometry (..), LapPick (..),
                                              LiveCard (..), LiveEntry (..),
                                              Pair (..), anchored, axesInOrder,
                                              axisFromKey, axisKey, axisLabel,
                                              axisNotice, axisXs, baseIndex,
                                              baselineFromKey, baselineKey,
                                              baselineLabel, baselineRole,
                                              baselinesInOrder,
                                              chartTypeFromKey, chartTypeKey,
                                              chartTypeLabel, chartTypeReady,
                                              chartTypeTraces,
                                              chartTypesInOrder,
                                              comparisonIsLive, defaultAxis,
                                              defaultChartType, deltaFormula,
                                              deltasAgainst, endedNotice,
                                              addCar, frontSeries, keepCars,
                                              lapButtons, maxCars,
                                              pickReference, removeCar,
                                              Added (..), GroupPick (..),
                                              WithGroups (..), addedCars,
                                              addedLaps, lapAgainst, withGroups,
                                              lapChoiceFromKey, lapChoiceKey,
                                              lapChoiceLabel, lapChoiceShort,
                                              lapChoicesOffered, lapFor,
                                              lapPicks, lapShown, leadingPair,
                                              liveCardRows, liveCardStep,
                                              liveComparison, liveDrivers,
                                              liveLapLines,
                                              liveMissingReference,
                                              liveNoLapFor, missingReference,
                                              noLapFor, noneHasLap, pairWith)
import           Common.ComparisonCard       (CardControl (..), CardLayout (..),
                                              ChartFirst (..), ChartMode (..),
                                              Side (..), carSelectWidth,
                                              cardLayout, chartFirstAreas,
                                              chartFirstFor, chartFirstSideMin,
                                              columnGap, controlMaxWidth,
                                              controlWidth, curveInset,
                                              defaultControl,
                                              defaultControlSide, defaultMode,
                                              insideAxisLabels, modeEnabled,
                                              modeFromKey, modeKey, modeLabel,
                                              modeOption, modesInOrder,
                                              otherSide, rowHeight, rowTitle,
                                              shownMode, showsNames,
                                              showsValues, singleRowHeight,
                                              stackedLayout,
                                              tracesInset, valueHeight,
                                              valueWidth, valuesFit,
                                              valuesFitMeasured, valuesRowFits,
                                              valuesRowHeight, vsBeside)
import qualified Common.FixedLayouts         as Fixed
import           Common.Group                (ComparisonPick (..), PickSource (..),
                                              GroupDraft (..), GroupEdit (..),
                                              GroupSession (..), SeasonOption (..),
                                              SeasonPick (..), gpLabel, seasonHint, seasonOptions,
                                              SessionChoice (..), addedSessions,
                                              applyGroupEdit, autoName, bestPerSession,
                                              fromTag,
                                              cardCountText, cardGroups,
                                              cardsInGroup, choicesHint,
                                              chosenName, gpShortName,
                                              sessionTag,
                                              comparisonLimit, comparisonPick,
                                              draftReady, freshGroupId,
                                              groupDraft, highlightedDrivers,
                                              readGroupSession,
                                              isAutoName, otherDrivers,
                                              renderGroupSession,
                                              sessionChoices, uniqueName)
import           Common.Format               (ClockForm (..), formatClock,
                                              formatCountdown, formatDelta,
                                              formatFixed, formatTrimmed,
                                              noData)
import           Common.Highlight            (shortcutClickable,
                                              shortcutFromStored, storedShortcut,
                                              toggleShortcut, withShortcut)
import           Common.Layout               (canvasSpan, catalog, clampToMin,
                                              firstHole, fitsAt,
                                              freshWidgetId, gridDivisions,
                                              minHeightFor, minWidthFor,
                                              overlaps, slotStyle, snapTo,
                                              spanCss, touchesTopRight,
                                              widgetTypeLabel)
import           Common.Origin               (Origin (..), Source (..),
                                              Sourced (..), fetchedAtHeader,
                                              originFrom, originHeader,
                                              originLabel, originNotice,
                                              sourceFrom, sourceHeader,
                                              sourceLabel, sourceName,
                                              sourcedFrom, sourcedHeaders)
import           Common.Pair                 (CardPair (..), Junction (..),
                                              alignColumns, junctionOf,
                                              keepPaired, moveJunction)
import           Common.Pilots               (Inks (..), highlightEdge,
                                              highlightFill, inksOr, pilotInks,
                                              pilotTable, pilotTeams)
import           Common.Push                 (Drag (..), applyDrag)
import           Common.RaceControl          (MessageKind (..), RaceControl (..),
                                              circuitClock, clockAt,
                                              defaultKinds, inSessionWindow,
                                              kindCounts, kindsFromStored,
                                              messageDriver, messageKind,
                                              messageKinds, raceControlLead,
                                              sessionMessages, shownMessages,
                                              storedKinds)
import           Common.OwnLayouts           (OwnLayout (..), Template (..), addCopy,
                                              addFromTemplate, deleteOwn,
                                              freshLayoutId, ownLayout,
                                              readOwnLayouts, renameOwn,
                                              saveOwnLayouts, startingLayouts,
                                              templateCards, templates)
import           Common.Radio                (RadioMessage (..), sessionRadio, shownRadio)
import           Common.Route               (comparisonPathFor,
                                              driverCodesParam, driversListParam,
                                              driversParam,
                                              driversPathFor, f1tvPath,
                                              historicalPathFor, livePathFor,
                                              seasonPath)
import           Common.Saved                (Restored (..), Shown (..),
                                              atFactory, factoryControls,
                                              factoryShown, resetQuestion, restoreLayout,
                                              sameShown, saveLayout, savedKey,
                                              unfitNote)
import           Common.Session              (CircuitRound (..), SeasonRace (..), sameCircuit,
                                              SeasonSession (..),
                                              SessionCode (..), SessionKey (..),
                                              SessionPick (..), feedName,
                                              chosenDelay, deferrable,
                                              fetchedSession,
                                              latestStartedKey, notRunShown,
                                              notRunYet, queryWith,
                                              readSessionCode, readSessionKey,
                                              renderSessionKey, rollingKey,
                                              selectorLabel, selectorRaces,
                                              sessionCodeText, sessionFromUrl,
                                              sessionQuery, sessionStarted)
import           Common.Shown                (Arrivals, DelayChoice (..),
                                              DelayMode (..), Fetched (..),
                                              Indicator (..), Kept (..),
                                              choiceDelay, choiceOnOpen,
                                              modeFromStored, storedMode,
                                              Poll (..), PollEvent (..),
                                              canRequest, delayDefaultSeconds,
                                              delayFromUrl, delayMaxSeconds,
                                              delayQuery,
                                              delayNote, delayWait,
                                              delayWaitLabel, delayedPoll,
                                              noticesHeldLabel,
                                              radioHeldLabel,
                                              readingsHeldLabel,
                                              delayedShown, fetchedAtLabel,
                                              fetchedEvent,
                                              historicalRetrySeconds,
                                              indicatorClass, indicatorFrom,
                                              indicatorTooltip, keepLast,
                                              keptNothing, landed,
                                              liveRefreshSeconds,
                                              liveRequestTimeoutSeconds,
                                              nextRequest, pollIdle, pollStep,
                                              readDelay, recordArrival,
                                              shownAge)
import           Common.Traces               (Channel (..), TraceLayout (..),
                                              TracePiece (..), TraceRows (..),
                                              axisEnd, axisEndLabel, boundaryXs,
                                              channelCaption, channelHeight,
                                              channelLabel, channelRange,
                                              channelTop, channelsInOrder,
                                              channelsSpan, frontierXs,
                                              pieceFlex, readSamples,
                                              samplesStart, spanPiece,
                                              traceChannels, traceLayout,
                                              toggleChannel, tracePoints,
                                              traceVertices, traceXs, tracesHeight,
                                              xPercent)
import           Common.Types                (ArchiveCut (..), BandFlag (..),
                                              BandPiece (..), CardGroup (..),
                                              ComparisonEntry (..),
                                              Countdown (..), DriverEntry (..),
                                              GroupId (..),
                                              DriverStatus (..),
                                              F1TVAccount (..),
                                              HistoricalStat (..),
                                              LapComparison (..),
                                              LapProgress (..), Layout (..),
                                              LayoutId (..), LiveTable (..),
                                              LiveTimingRow (..), RowBreak (..),
                                              SectorMark (..),
                                              SessionClock (..),
                                              SessionInfo (..),
                                              SessionState (..),
                                              StartNotice (..), StatEntity (..),
                                              StateBasis (..),
                                              StateReading (..),
                                              TelemetryGap (..),
                                              TracePoint (..),
                                              TrackCondition (..),
                                              TyreStint (..), UpNext (..),
                                              WidgetConfig (..), WidgetId (..),
                                              WidgetType (..), bandMark,
                                              bandNote, bandPieces, bandRight,
                                              bestLapMarks, catchUp, clockLabel,
                                              countdownText, cutOffLabel,
                                              emptyLiveRow, flagName, lapLabel,
                                              lapSeconds, noParams, overCutOff,
                                              pieceFlag, pieceSeparator,
                                              pieceWord, rowBreaks,
                                              sessionInProgress, sessionIsLive,
                                              sessionRolling, sessionStateFrom,
                                              sessionStateLabel,
                                              sessionStateWord, sessionTitle,
                                              shownClock, shownNext, showsClock,
                                              statusLabel, tickClock, tickDown,
                                              upNextLabel, waitingSession,
                                              waitingTable)
import           Common.TyreStrategy         (SetBar (..), SetRow (..),
                                              barNotches, carriesStints,
                                              compoundClass, compoundLegend,
                                              gridLines, lapTicks, leftStyle,
                                              notOutYet, rowLabel, scaleLabel,
                                              setRows, setStyle, stintScale,
                                              stintTitle, tyreSets)
import           Common.Weather              (Gauge (..), Plot (..),
                                              Weather (..), WeatherReading (..),
                                              bandGaugesKey, carouselKey,
                                              compassPoint, gaugeSeries,
                                              gaugeText, gauges,
                                              gaugesFromStored, pickedIndex,
                                              plotLines, plotRange, plots,
                                              plottedGauges, plottedGaugesKey,
                                              shownGaugesKey, shownReadings,
                                              steadyReadings, stepIndex,
                                              stepPoints, storedGauges)
import           Config                      (Config (..), openF1Log,
                                              telemetrySocket)
import           Control.Concurrent          (ThreadId, forkIO, threadDelay)
import           Control.Concurrent.MVar     (MVar, newEmptyMVar, newMVar,
                                              putMVar, readMVar, takeMVar)
import           Control.Exception           (ErrorCall (..), SomeException,
                                              bracket, evaluate, fromException,
                                              throwIO, try)
import           Data.Aeson                  (FromJSON (..), Value (..),
                                              decodeStrictText, eitherDecode,
                                              eitherDecodeStrict, encode,
                                              object, toJSON, (.=))
import qualified Data.Aeson.KeyMap           as KM
import           Data.Aeson.Types            (parseEither)
import           Data.ByteString             (ByteString)
import qualified Data.ByteString             as BS
import qualified Data.ByteString.Char8       as BC
import qualified Data.ByteString.Lazy        as LBS
import           Data.Either                 (isLeft)
import           Data.IORef                  (atomicModifyIORef', newIORef,
                                              readIORef)
import           Data.List                   (find, isPrefixOf, isSubsequenceOf,
                                              nub)
import qualified Data.List.NonEmpty          as NE
import qualified Data.Map.Strict             as Map
import           Data.Maybe                  (fromMaybe, isJust, isNothing,
                                              listToMaybe, mapMaybe)
import           Data.Proxy                  (Proxy (..))
import qualified Data.Set                    as Set
import qualified Data.Text                   as T
import qualified Data.Text.Encoding          as TE
import           Data.Time.Calendar          (Day, fromGregorian)
import           Data.Time.Clock             (NominalDiffTime, UTCTime (..),
                                              addUTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX       (utcTimeToPOSIXSeconds)
import           E2eDatos                    (feedP3, harJson)
import           GHC.Conc                    (ThreadStatus (..), atomically,
                                              readTVarIO, threadStatus, writeTVar)
import           GHC.TypeLits                (symbolVal)
import qualified Handler.Comparison.Context  as Comparison
import           Handler.Comparison.Helper   (RawComparison, assembleComparison,
                                              comparable)
import qualified Handler.Comparison.Helper   as Comparison
import qualified Handler.Drivers             as Drivers
import qualified Handler.Drivers.Context     as Drivers
import           Handler.Drivers.Helper      (RawDriver, assembleDrivers)
import qualified Handler.Drivers.Helper      as Drivers
import qualified Handler.FastF1.Helper       as FastF1
import           Handler.Feed.Helper         (FeedFlag (..), FeedLive (..),
                                              FeedNotice (..),
                                              FeedRaceControl (..), FeedRadio (..),
                                              FeedRow (..), FeedSession (..),
                                              FeedStatus (..), FeedTrack (..),
                                              FeedWeather (..))
import           Handler.Feed.Manager       (feedTimeoutSeconds)
import           Handler.Historical.Helper   (Root, StandingsAt (..),
                                              assembleConstructorStats,
                                              assembleStats, historicalFreshFor,
                                              keptStandings, keptToday,
                                              parseNum, resolveStandings,
                                              servedToday)
import           Handler.Historical.Manager  (jolpicaRoute, standingsUrl)
import           Handler.Live.Helper         (Announced (..),
                                              CalendarEntry (..),
                                              ClockVerdict (..), FastF1Lap (..),
                                              FastF1CalendarSession (..),
                                              FastF1RaceControl (..),
                                              FastF1Session (..),
                                              FastF1Stints (..),
                                              FastF1Weather (..),
                                              FeedVerdict (..), Handover (..),
                                              Notice (..),
                                              Of1Interval, Of1Lap (..),
                                              Of1Listed (..), Of1Meeting (..),
                                              Of1Position (..), Of1Result (..),
                                              Of1Session (..), PastKeep (..),
                                              PendingStep (..), advanceClock,
                                              addedSamples, announcedAt,
                                              assembleRows,
                                              calendarEntries, chequeredGrace,
                                              classificationGaps,
                                              classificationTime, clockVerdict,
                                              closesFeedWindow, derivedState,
                                              driverEntryOf, endMargin,
                                              entryDriverOf1, fastf1Lap,
                                              fastf1Session, feedRaceControl,
                                              feedRadio, feedRows,
                                              feedSession, feedStatus,
                                              feedVerdict, feedWindowLead,
                                              feedWindowOpen, fetchFailure,
                                              finaliseBox, formatLap,
                                              freezeClock, handover,
                                              handoverPhotoDue,
                                              handoverPhotoPeriod,
                                              inheritFinalised,
                                              lapProgress, latestByDriver,
                                              matchSession, meetingNames,
                                              needsOpenF1Stints,
                                              openf1ClockIdle,
                                              openf1ClockPeriod, openf1MinGap,
                                              openf1Session, orderedPositions,
                                              parseFeedInstant, parseGmtOffset,
                                              parseNotice,
                                              parseRemaining, pastKeep,
                                              pastRaceControl, pastStints,
                                              pastWeather, rawDriverOf1,
                                              readWeatherLines, rememberSectors, rememberEnd,
                                              rememberWeather, schedule,
                                              sectorsAddingUp, servedFromBox,
                                              sessionBestLap, sessionClock,
                                              sessionFinalised,
                                              sessionTypeOf, settlePending,
                                              stillRecent, trackCondition,
                                              upNext, upcomingSchedule, weatherFile, weatherLine,
                                              newRadio, pastRadio, radioFileOf, radioLine,
                                              readRadioLines, storedRadio,
                                              withEndedAgo, withLapSectors)
import qualified Handler.Live.Context        as LiveContext
import qualified Handler.Live.Manager        as LiveManager
import           Handler.OpenF1.Helper       (Answer (..), Of1Driver (..),
                                              Of1Stint (..), alwaysWritten,
                                              answerOf, assembleStints,
                                              brakeWait, brakeWindow,
                                              requestLine)
import           Handler.OpenF1.Manager      (endsAfter, latestSession,
                                              openf1Config)
import qualified Handler.PublicApi.Helper    as PublicApi
import           Handler.PublicApi.Manager   (publicApiConfig)
import           Handler.Query.Helper        (sessionKeyParam)
import           Handler.Season.Helper       (FastF1Event (..),
                                              JolpicaRace (..), readJolpica,
                                              seasonHasStarted, seasonRaces,
                                              seasonYear, withFastF1Names)
import qualified Network.HTTP.Client         as Client
import           Network.HTTP.Req            (HttpException (..),
                                              queryParamToList, renderUrl)
import qualified Network.HTTP.Req            as Req
import qualified Network.Socket              as Socket
import qualified Network.Socket.ByteString   as SocketBS
import           Outcome                    (Outcome (..), Rejection (..),
                                              rejectionFor)
import           Provenance                  (FetchedAtHeaderName,
                                              OriginHeaderName,
                                              Provenanced (..),
                                              SourceHeaderName, WithProvenance,
                                              fetchedAtText, isoInstant,
                                              withProvenance)
import           Servant.API                 (ResponseHeader (..), getResponse,
                                              lookupResponseHeader)
import           Sync                        (joinFlight, newFlights)
import           System.Directory            (createDirectory, doesFileExist,
                                              getTemporaryDirectory,
                                              removePathForcibly)
import           System.FilePath             ((</>))
import           System.IO                   (hGetContents)
import           System.Process              (CreateProcess (..),
                                              StdStream (..), createProcess,
                                              proc, waitForProcess)
import           System.Timeout              (timeout)
import           Test.Hspec
import           Test.Hspec.QuickCheck       (prop)
import           Test.QuickCheck             (Gen, NonNegative (..), Positive (..),
                                              Property, arbitrary, choose,
                                              counterexample, elements, forAll,
                                              listOf, sublistOf, vectorOf,
                                              (.&&.), (===), (==>))

main :: IO ()
main = hspec $ do
  describe "telemetrySocket" $ do
    it "sin la variable, el backend habla por TCP" $
      telemetrySocket Nothing `shouldBe` Nothing

    it "vacía cuenta como no definida" $
      telemetrySocket (Just "") `shouldBe` Nothing

    it "con una ruta, esa ruta" $
      telemetrySocket (Just "/run/user/1000/dashboardF1/fastf1-8080.sock")
        `shouldBe` Just "/run/user/1000/dashboardF1/fastf1-8080.sock"

  describe "openF1Log" $ do
    it "sin la variable, solo los fallos" $
      openF1Log Nothing `shouldBe` False

    it "vacía cuenta como no definida" $
      openF1Log (Just "") `shouldBe` False

    it "con cualquier valor, todas las peticiones" $
      openF1Log (Just "1") `shouldBe` True

  describe "assembleStats" $ do
    it "emite una fila por piloto, en el orden de la clasificación y con la identidad completa" $
      driverStatsOf driverStandings
        `shouldBe`
          [ HistoricalStat DriverStat "VER" "Max" "Verstappen" 393 (Just 9) (Just 1)
          , HistoricalStat DriverStat "NOR" "Lando" "Norris" 331 (Just 3) (Just 2)
          ]

    -- Las dos métricas dejaron de descartarse igual el 2026-08-24: con una fila
    -- por entidad, `points` ilegible no tiene dónde caerse solo.
    it "descarta al piloto entero cuando `points` no parsea, aunque `wins` sí" $
      driverStatsOf unparseablePoints `shouldBe` []

    it "conserva al piloto con hsWins en Nothing cuando `wins` no parsea" $
      driverStatsOf unparseableWins
        `shouldBe` [HistoricalStat DriverStat "HAM" "Lewis" "Hamilton" 183 Nothing (Just 5)]

    it "usa el apellido como código cuando Jolpica omite `code`" $
      driverStatsOf driverWithoutCode
        `shouldBe` [HistoricalStat DriverStat "Bortoleto" "Gabriel" "Bortoleto" 12 (Just 0) (Just 18)]

    it "deja hsWins en Nothing cuando Jolpica no publica `wins`" $
      driverStatsOf driverWithoutWins
        `shouldBe` [HistoricalStat DriverStat "ALO" "Fernando" "Alonso" 24 Nothing (Just 9)]

    it "devuelve [] cuando la respuesta no trae la clave DriverStandings" $
      driverStatsOf standingsListWithoutKeys `shouldBe` []

    -- El puesto oficial de Jolpica, con los empates ya resueltos (en la ronda 16 de
    -- 2026, tres pilotos con 7 puntos salen 15.º, 16.º y 17.º).
    it "el puesto sale de `positionText`; uno que no es número queda sin puesto" $
      -- «D» es como Ergast escribe a un excluido. Se siembra también el que sí es
      -- número, para que la aserción no pase con el puesto siempre vacío.
      map (fmap hsPosition . driverStatsOf . withPosition)
          [ "\"position\":\"15\",\"positionText\":\"15\""
          , "\"position\":\"22\",\"positionText\":\"D\""
          , "\"positionText\":\"-\""
          ]
        `shouldBe` [[Just 15], [Nothing], [Nothing]]

    it "sin `positionText` vale `position`, y sin ninguno no hay puesto" $
      map (fmap hsPosition . driverStatsOf . withPosition)
          ["\"position\":\"16\"", ""]
        `shouldBe` [[Just 16], [Nothing]]

    it "ignora la clasificación de constructores" $
      driverStatsOf constructorStandings `shouldBe` []

  describe "assembleConstructorStats" $ do
    it "emite una fila por constructor, con `constructorId` en hsCode y `name` en hsFamilyName" $
      constructorStatsOf constructorStandings
        `shouldBe`
          [ HistoricalStat ConstructorStat "red_bull" "" "Red Bull" 712 (Just 12) (Just 1)
          , HistoricalStat ConstructorStat "mclaren" "" "McLaren" 640 (Just 9) (Just 2)
          ]

    it "devuelve [] cuando la respuesta no trae la clave ConstructorStandings" $
      constructorStatsOf standingsListWithoutKeys `shouldBe` []

    it "ignora la clasificación de pilotos" $
      constructorStatsOf driverStandings `shouldBe` []

  describe "parseNum" $ do
    prop "recupera cualquier entero mostrado como cadena (forma de points/wins en Ergast)"
      roundTripsInt
    prop "es inversa de `show` sobre Double bien formados" roundTripsDouble

    it "es Nothing sobre los textos no numéricos que puede traer Ergast" $ do
      parseNum "" `shouldBe` Nothing
      parseNum "n/a" `shouldBe` Nothing
      parseNum "-" `shouldBe` Nothing
      parseNum "12 points" `shouldBe` Nothing

  describe "assembleComparison" $ do
    it "mapea los coches en el orden pedido, la referencia primero, con sus sectores y su traza" $
      comparisonOf comparisonObject
        `shouldBe`
          MkLapComparison
            { lcEntries =
                [ MkComparisonEntry
                    { ceCar = "16", ceDriver = "LEC", ceLap = "1:29.512", cePart = Just "Q3"
                    , ceSectors = Just (29.0, 31.0, 29.512)
                    , ceFrontiers = Just (1210.5, 2650.25)
                    , ceTrace =
                        [ MkTracePoint 0.0 0.0 287.0 1.0 0.0
                        , MkTracePoint 89.512 5100.0 301.0 1.0 0.0
                        ]
                    }
                , MkComparisonEntry
                    { ceCar = "1", ceDriver = "NOR", ceLap = "1:29.345", cePart = Just "Q3"
                    , ceSectors = Just (29.048, 30.871, 29.426)
                    , ceFrontiers = Nothing
                    , ceTrace = []
                    }
                ]
            , lcSamples = 2
            , lcNotice = ""
            , lcTelemetry = Nothing
            , lcCut = Nothing
            }

    it "pasa tal cual lo que falta de la telemetría, si el microservicio lo manda" $
      lcTelemetry (comparisonOf comparisonWithGap)
        `shouldBe` Just (MkTelemetryGap 0.0421 "2026-11-07T00:40:05Z")

    it "pasa tal cual dónde acaba el archivo cortado; sin saber cuántas tuvo, sin ellas" $
      map (lcCut . comparisonOf) [comparisonCut, comparisonCutUnknown, comparisonWithGap]
        `shouldBe` [Just (MkArchiveCut 56 (Just 71)), Just (MkArchiveCut 23 Nothing), Nothing]

    it "decodifica un coche sin vuelta en vez de tumbar el objeto" $ do
      -- El caso medido en Monza (el 16) y Zandvoort (el 87 y el 3): el servicio
      -- emite el coche sin sectores ni tiempo, y decidir es del Context.
      let c = comparisonOf comparisonWithoutLap
      map ceSectors (lcEntries c) `shouldBe` [Nothing, Just (29.048, 30.871, 29.426)]
      map ceLap (lcEntries c) `shouldBe` ["", "1:29.345"]
      comparable c `shouldBe` True

    it "no da por comparable una comparación en la que ningún coche tiene vuelta" $
      comparable (comparisonOf comparisonWithoutLaps) `shouldBe` False

  describe "LapComparison en JSON" $ do
    let bare = MkLapComparison {lcEntries = [], lcSamples = 0, lcNotice = "", lcTelemetry = Nothing, lcCut = Nothing}
    it "sin lcTelemetry o con null se lee como Nothing, como lo grabado de antes" $ do
      eitherDecodeStrict "{\"lcEntries\":[],\"lcSamples\":0,\"lcNotice\":\"\"}" `shouldBe` Right bare
      eitherDecodeStrict "{\"lcEntries\":[],\"lcSamples\":0,\"lcNotice\":\"\",\"lcTelemetry\":null}"
        `shouldBe` Right bare
      eitherDecodeStrict "{\"lcEntries\":[],\"lcSamples\":0,\"lcNotice\":\"\",\"lcCut\":null}"
        `shouldBe` Right bare

    it "lo que falta de la telemetría va y vuelve igual" $ do
      let c = bare {lcSamples = 100, lcTelemetry = Just (MkTelemetryGap 0.04 "2026-11-07T00:40:00Z")}
      eitherDecode (encode c) `shouldBe` Right c

    it "dónde acaba el archivo cortado va y vuelve igual, sepa o no cuántas tuvo" $
      [ eitherDecode (encode c) | k <- [Just 71, Nothing], let c = bare {lcCut = Just (MkArchiveCut 56 k)} ]
        `shouldBe` [ Right (bare {lcCut = Just (MkArchiveCut 56 k)}) | k <- [Just 71, Nothing] ]

    it "sin lcNotice no se lee: lo de antes sigue siendo obligatorio" $
      (eitherDecodeStrict "{\"lcEntries\":[],\"lcSamples\":0}" :: Either String LapComparison)
        `shouldSatisfy` either (const True) (const False)

  describe "Comparison.adjustSamples" $ do
    it "deja tal cual 0 y lo que ya está en 60–250 de 5 en 5, sin aviso" $
      map Comparison.adjustSamples [0, 60, 100, 250] `shouldBe` [(0, ""), (60, ""), (100, ""), (250, "")]

    it "lleva lo de fuera al borde y lo negativo a 0, con el aviso" $ do
      Comparison.adjustSamples 30 `shouldBe` (60, "samples=30 fuera de 60–250 de 5 en 5: se usó 60")
      Comparison.adjustSamples 1 `shouldBe` (60, "samples=1 fuera de 60–250 de 5 en 5: se usó 60")
      Comparison.adjustSamples 300 `shouldBe` (250, "samples=300 fuera de 60–250 de 5 en 5: se usó 250")
      Comparison.adjustSamples (-5) `shouldBe` (0, "samples=-5 fuera de 60–250 de 5 en 5: se usó 0")

    it "lleva lo que no es múltiplo de 5 al más cercano" $
      map (fst . Comparison.adjustSamples) [61, 62, 63, 64, 248, 249] `shouldBe` [60, 60, 65, 65, 250, 250]

    prop "siempre da 0 o un múltiplo de 5 entre 60 y 250, y ajustarlo otra vez no lo mueve" $ \n ->
      let used = fst (Comparison.adjustSamples n)
       in (used == 0 || (used >= 60 && used <= 250 && used `mod` 5 == 0))
            && Comparison.adjustSamples used == (used, "")

  describe "Comparison.resolveParams" $ do
    it "sin parámetros compara los dos coches del dummy, la referencia primero y sin trazas" $
      Comparison.resolveParams Nothing Nothing Nothing `shouldBe` Right (("latest", "16,1", 0), "")

    it "respeta el parámetro presente y deja el ausente en su defecto" $ do
      Comparison.resolveParams (Just "2026-13-Q") Nothing Nothing
        `shouldBe` Right (("2026-13-Q", "16,1", 0), "")
      Comparison.resolveParams Nothing (Just "44,63") (Just 100)
        `shouldBe` Right (("latest", "44,63", 100), "")

    it "ajusta las muestras en la clave y devuelve el aviso aparte" $
      Comparison.resolveParams Nothing Nothing (Just 30)
        `shouldBe` Right (("latest", "16,1", 60), "samples=30 fuera de 60–250 de 5 en 5: se usó 60")

    it "rechaza un parámetro escrito pero vacío con su motivo, aunque el otro sea bueno" $ do
      Comparison.resolveParams (Just "") (Just "44,63") Nothing
        `shouldBe` Left (BadRequest "session está vacío: omítelo para usar la sesión por defecto")
      Comparison.resolveParams Nothing (Just "") Nothing
        `shouldBe` Left (BadRequest "drivers está vacío: omítelo para comparar los coches por defecto")

  describe "Sync.joinFlight" $ do
    -- La acción cuenta sus ejecuciones y espera a que se la suelte. La segunda llamada se
    -- lanza cuando la primera ya corre, y se suelta cuando la segunda está bloqueada: o
    -- esperando a la primera, o —si no se juntaran— dentro de su propia acción.
    let today = Nothing :: Maybe (Int, Int)
        counting calls release finish = do
          atomicModifyIORef' calls (\n -> (n + 1, ()))
          _ <- readMVar release
          finish

    it "dos a la vez con la misma clave: la acción corre una vez y las dos reciben lo mismo" $ do
      flights <- newFlights
      calls   <- newIORef (0 :: Int)
      release <- newEmptyMVar
      let act = counting calls release (pure ["filas"])
      (_, first) <- forkResult (joinFlight flights today act)
      waitFor ((== 1) <$> readIORef calls)
      (tid, second) <- forkResult (joinFlight flights today act)
      waitFor (isBlocked tid)
      putMVar release ()
      a <- takeMVar first
      b <- takeMVar second
      readIORef calls `shouldReturn` 1
      either (const Nothing) Just a `shouldBe` Just ["filas" :: T.Text]
      either (const Nothing) Just b `shouldBe` Just ["filas"]

    it "si la que corre falla, la que espera recibe el mismo fallo sin volver a intentarlo" $ do
      flights <- newFlights
      calls   <- newIORef (0 :: Int)
      release <- newEmptyMVar
      let act = counting calls release (throwIO (ErrorCall "jolpica") :: IO [T.Text])
      (_, first) <- forkResult (joinFlight flights today act)
      waitFor ((== 1) <$> readIORef calls)
      (tid, second) <- forkResult (joinFlight flights today act)
      waitFor (isBlocked tid)
      putMVar release ()
      a <- takeMVar first
      b <- takeMVar second
      readIORef calls `shouldReturn` 1
      errorCallOf a `shouldBe` Just (ErrorCall "jolpica")
      errorCallOf b `shouldBe` Just (ErrorCall "jolpica")

    it "al acabar la clave queda libre: la siguiente llamada vuelve a correr la acción" $ do
      flights <- newFlights
      calls   <- newIORef (0 :: Int)
      release <- newMVar ()
      let act = counting calls release (pure ["filas" :: T.Text])
      _ <- joinFlight flights today act
      _ <- joinFlight flights today act
      readIORef calls `shouldReturn` 2

    it "con otra clave no espera a la que está en marcha" $ do
      flights <- newFlights
      calls   <- newIORef (0 :: Int)
      release <- newEmptyMVar
      (_, first) <- forkResult (joinFlight flights today (counting calls release (pure ["hoy" :: T.Text])))
      waitFor ((== 1) <$> readIORef calls)
      timeout 1000000 (joinFlight flights (Just (2026, 18)) (pure ["ronda"]))
        `shouldReturn` Just ["ronda"]
      putMVar release ()
      _ <- takeMVar first
      pure ()

  describe "Outcome.rejectionFor" $ do
    -- La parte pura del discriminador 400/503. Los cuerpos son los que el
    -- microservicio emite de verdad, copiados de la medición del 2026-08-14: el
    -- `detail` de FastAPI viaja en UTF-8 y con acentos, que es justo lo que un
    -- `show` del ByteString destrozaría.
    it "un 400 es culpa del cliente y conserva el detail del servicio" $
      rejectionFor 400 "{\"detail\":\"drivers debe ser exactamente dos n\195\186meros de coche\"}"
        `shouldBe` Just (BadRequest "drivers debe ser exactamente dos números de coche")

    it "un 404 es su propio caso y no un 400 con otro texto" $
      rejectionFor 404 "{\"detail\":\"sesi\195\179n no resoluble (2026, 99, R)\"}"
        `shouldBe` Just (NotFound "sesión no resoluble (2026, 99, R)")

    it "un 5xx no es culpa del cliente: vuelve a la escalera de degradado" $ do
      -- La invariante que protege el arreglo de cometer la confusión al revés.
      rejectionFor 500 "{\"detail\":\"boom\"}" `shouldBe` Nothing
      rejectionFor 503 "" `shouldBe` Nothing

    it "un 2xx tampoco se clasifica, aunque traiga detail" $
      rejectionFor 200 "{\"detail\":\"no\"}" `shouldBe` Nothing

    it "un cuerpo sin detail o que no es JSON se sirve entero, sin explotar" $ do
      -- Un mensaje feo del servicio informa más que uno bonito inventado aquí.
      rejectionFor 400 "Bad Request" `shouldBe` Just (BadRequest "Bad Request")
      rejectionFor 400 "{\"error\":\"otra forma\"}"
        `shouldBe` Just (BadRequest "{\"error\":\"otra forma\"}")

    it "un cuerpo vacío cae al respaldo en vez de a un texto en blanco" $ do
      rejectionFor 400 "" `shouldBe` Just (BadRequest "petición mal formada")
      rejectionFor 404 "   " `shouldBe` Just (NotFound "el recurso no existe")

  describe "assembleDrivers" $ do
    it "mapea la parrilla conservando el orden que le da FastF1, no el numérico" $
      -- El orden de una carrera cargada es el de clasificación (1, 3, 12, 16…),
      -- y es información que solo el servicio tiene. Ordenar para presentar es
      -- del widget; aquí reordenar la destruiría.
      driversOf driverGrid
        `shouldBe`
          [ MkDriverEntry "1" "NOR" "McLaren"
          , MkDriverEntry "3" "VER" "Red Bull Racing"
          , MkDriverEntry "16" "LEC" "Ferrari"
          ]

    it "deja pasar el coche cuyo acrónimo no resuelve, con deCode repitiendo el número" $
      -- El fallback de `_driver_label` en el microservicio. Filtrarlo daría una
      -- parrilla incompleta sin decirlo: el coche está en la sesión aunque no se
      -- sepa quién lo lleva.
      driversOf gridWithUnresolvedCode
        `shouldBe`
          [ MkDriverEntry "1" "NOR" "McLaren"
          , MkDriverEntry "44" "44" ""
          ]

    it "decodifica la parrilla de un servicio sin equipo en vez de tumbar la lista" $ do
      -- El caso del microservicio viejo todavía en pie, igual que el de los
      -- números de coche en Comparison: con `.:` toda la parrilla caería al
      -- dummy en silencio. Se pierde la decoración, no la traducción.
      let old = driversOf gridWithoutTeam
      map deTeam old `shouldBe` ["", ""]
      map deCode old `shouldBe` ["NOR", "LEC"]

    it "devuelve [] sobre una sesión sin parrilla publicada" $
      -- Es este [] el que hace que el criterio de fallo del Context vuelva a ser
      -- el simple, a diferencia del `comparable` de Comparison.
      driversOf emptyArray `shouldBe` []

  describe "Drivers.resolveParams" $ do
    it "sin parámetro consulta la última carrera, como los otros dos endpoints" $
      Drivers.resolveParams Nothing `shouldBe` Right "latest"

    it "respeta la sesión presente" $
      Drivers.resolveParams (Just "2026-13-Q") `shouldBe` Right "2026-13-Q"

    it "rechaza la sesión escrita pero vacía con su motivo" $
      Drivers.resolveParams (Just "")
        `shouldBe` Left (BadRequest "session está vacío: omítelo para usar la sesión por defecto")

    it "solo la cadena vacía es vacía: un valor de espacios pasa tal cual" $
      Drivers.resolveParams (Just " ") `shouldBe` Right " "

  describe "driversPathFor" $ do
    it "sin sesión da el path desnudo, que es el caso normal del widget" $
      driversPathFor Nothing `shouldBe` "/api/drivers"

    it "con sesión la pone en el query, y no hay segundo parámetro que omitir" $
      driversPathFor (Just "2026-13-R") `shouldBe` "/api/drivers?session=2026-13-R"

  -- Único `describe` de la suite cuyos casos afirman que un fixture __no__
  -- decodifica, y por eso es el único que usa `tryOf1Drivers` en vez de un helper
  -- que aborte. `Of1Driver` es la puerta de entrada de dos áreas —Live y
  -- TyreStrategy— y su número y su acrónimo son obligatorios: lo que se fija aquí
  -- es que ese «todo o nada» sea el criterio y no una casualidad, porque es lo que
  -- decide si la tabla cae a cache/dummy o se sirve a medias. El equipo, no: nulo o
  -- ausente, sale vacío.
  --
  -- El camino feliz ya estaba cubierto de rebote —`stintsOf` y `rowsOf` decodifican
  -- esta misma parrilla y abortan si falla—, así que lo que estos casos añaden son
  -- las ramas negativas y el mapeo campo a campo.
  --
  -- El orden de salida __no__ se prueba, y es deliberado: las dos consumidoras
  -- usan la lista como tabla de búsqueda (`find` por `odNumber`) y reordenan lo que
  -- emiten, así que un caso de orden probaría a aeson y no a este repo.
  describe "Of1Driver" $ do
    it "mapea los tres campos e ignora las claves que no modela" $
      -- La respuesta real trae once claves; el tipo consume tres. Que las otras
      -- ocho no estorben es contrato del decode y no una propiedad de aeson que
      -- se pueda dar por supuesta: bastaría un `withObject` estricto para que la
      -- parrilla entera dejara de decodificar sin que nada más cambiara.
      fmap (map (\d -> (odNumber d, odAcronym d, odTeam d))) (tryOf1Drivers openF1Grid)
        `shouldBe` Right [(1, "NOR", "McLaren"), (16, "LEC", "Ferrari")]

    it "sin team_name, o con él a null, el equipo sale vacío y la parrilla sigue" $
      -- Como `assembleDrivers`: el equipo es decoración (`.:? … .!= ""`), y con él
      -- la traducción `driver_number → name_acronym` sigue llegando entera.
      map (fmap (map (\d -> (odNumber d, odAcronym d, odTeam d))) . tryOf1Drivers)
          [openF1GridWithoutTeam, openF1GridTeamNull]
        `shouldBe` replicate 2 (Right [(1, "NOR", "McLaren"), (16, "LEC", "")])

    it "sin name_acronym no decodifica, y eso tumba la parrilla entera" $
      -- Sin el acrónimo el área pierde la traducción `driver_number → name_acronym`:
      -- servir la tabla sin ella daría filas que el widget no puede etiquetar.
      tryOf1Drivers openF1GridWithoutAcronym `shouldSatisfy` isLeft

    it "con driver_number como cadena tampoco decodifica" $
      -- Los dos `/drivers` del repo discrepan en el tipo del mismo concepto: el de
      -- FastF1 emite el número como texto (ver `driverGrid`) y el de OpenF1 como
      -- entero. Confundirlos es el error que este caso ancla, y el fallo tiene que
      -- ser de lista entera: una fila descartada en silencio dejaría a un piloto
      -- fuera de la tabla con la red viva.
      tryOf1Drivers openF1GridNumberAsText `shouldSatisfy` isLeft

    it "una sesión sin parrilla publicada decodifica como []" $
      -- La sesión sin parrilla tiene que __decodificar__, no reventar: el `[]` es
      -- la puerta por la que los `Context` de Live y TyreStrategy degradan, porque
      -- su condición de éxito es `not (null rows)`. Las dos puertas acaban en
      -- cache/dummy, y este caso fija que esta pasa por la lista vacía y no por la
      -- excepción. Mismo papel que el `[]` de `assembleDrivers`.
      tryOf1Drivers emptyArray `shouldBe` Right []

  -- Primera cobertura del área TyreStrategy, y la única función del repo que
  -- cruza __dos__ respuestas: los stints traen
  -- `driver_number` y el acrónimo que el widget pinta solo está en `/drivers`.
  --
  -- El caso del `compound: null` __no reproduce dato de hoy__: medido el
  -- 2026-08-25 sobre 2268 stints de 44 sesiones, OpenF1 no emite un solo nulo en
  -- los cuatro campos consumidos. El nulo vive en la sesión __en curso__ (un stint
  -- empezado antes de que se publique su compuesto), que es donde se observó el
  -- 2026-08-19 —1 de 67— y donde no se puede volver a capturar a voluntad. Este
  -- fixture es, por tanto, la única forma de ejercitar la rama
  -- (2026-08-25).
  describe "assembleStints" $ do
    it "cruza los stints con la parrilla y ordena por acrónimo y vuelta de inicio" $
      -- El orden que llega es por piloto y luego por `stint_number`; el que sale
      -- es alfabético por acrónimo. LEC antes que NOR aunque el coche 1 venga
      -- primero en las dos respuestas.
      stintsOf openF1Grid stintArray
        `shouldBe`
          [ openF1Stint "LEC" "16" "SOFT" 1 2
          , openF1Stint "LEC" "16" "MEDIUM" 22 43
          , openF1Stint "NOR" "1" "MEDIUM" 1 2
          , openF1Stint "NOR" "1" "SOFT" 3 21
          ]

    it "pone el número, las vueltas de OpenF1 y la edad, y deja sin decir nuevo y mismo juego" $
      -- Las vueltas son las de OpenF1, de la de inicio a la de fin incluidas; la
      -- edad, `tyre_age_at_start`. Nuevo y mismo juego no los publica OpenF1, y
      -- `Nothing` es «no se sabe», no «no».
      stintsOf openF1Grid stintAgedThree
        `shouldBe`
          [ (openF1Stint "NOR" "1" "SOFT" 3 21) { tsAge = 3 } ]

    it "cuenta 0 la edad que llega nula o sin clave, sin omitir el stint" $
      -- Como en el feed («Cuenta 0»): una edad que falta no tumba el arreglo ni
      -- se lleva el tramo.
      stintsOf openF1Grid stintWithoutAge
        `shouldBe`
          [ openF1Stint "NOR" "1" "MEDIUM" 1 2
          , openF1Stint "NOR" "1" "SOFT" 3 21
          ]

    it "omite el stint sin compuesto y conserva los demás del mismo piloto" $
      -- La invariante del 2026-08-25, y la diferencia entre omitir un stint y
      -- tumbar el arreglo: con `o .: \"compound\"` sobre Text este fixture no
      -- decodificaba, `stintsOf` moría en el `error` y en producción el área
      -- entera degradaba al dummy con la red viva.
      stintsOf openF1Grid stintWithNullCompound
        `shouldBe`
          [ openF1Stint "NOR" "1" "MEDIUM" 1 2
          , openF1Stint "NOR" "1" "HARD" 22 47
          ]

    it "omite el stint sin vuelta de fin y conserva los demás del mismo piloto" $
      -- 0 nulos en 2358 stints medidos (2026-08-25 y 2026-11-20): protege la lista
      -- ante un dato nunca visto, por la misma puerta que el `compound` nulo.
      stintsOf openF1Grid stintWithNullLapEnd
        `shouldBe`
          [ openF1Stint "NOR" "1" "MEDIUM" 1 2
          , openF1Stint "NOR" "1" "HARD" 22 47
          ]

    it "trata la clave `compound` ausente igual que el nulo" $
      -- OpenF1 la emite siempre (2268 de 2268), así que esto protege el decode
      -- ante un cambio de contrato, no ante un dato visto. Con `.:?` las dos
      -- formas del no-dato entran por la misma rama.
      stintsOf openF1Grid stintWithoutCompoundKey `shouldBe` []

    it "omite el stint cuyo piloto no aparece en la parrilla" $
      -- Comportamiento vivo desde el 2026-08-11 y hasta ahora sin prueba. Es el otro
      -- descarte que comparte el `Maybe` del bloque `do`.
      stintsOf openF1Grid stintOfUnknownDriver
        `shouldBe` [openF1Stint "NOR" "1" "MEDIUM" 1 2]

    it "devuelve [] cuando la parrilla llega vacía, aunque haya stints" $
      -- No es simétrico del anterior por casualidad: sin parrilla no hay acrónimo
      -- que poner en `tsDriver`, así que ningún stint resuelve. Es este [] el que
      -- hace que el Context caiga a cache/dummy en vez de servir una tabla vacía.
      stintsOf emptyArray stintArray `shouldBe` []

    it "devuelve [] sobre una sesión sin stints publicados" $
      stintsOf openF1Grid emptyArray `shouldBe` []

  -- El contrato con @_feed_stints@ de @telemetry-service/feed.py@: sus nueve claves son
  -- los campos del DTO, y nuevo y mismo juego llegan siempre dichos.
  describe "TyreStint del feed" $
    it "decodifica un stint con las claves de _feed_stints" $
      eitherDecodeStrict feedStintBor `shouldBe` Right borStint

  -- Lo que `e2e/layouts.spec.ts` cuenta sobre lo generado: si cambia el guion, falla aquí
  -- antes que en el navegador.
  describe "E2eDatos" $ do
    it "la P3 da 22 filas, 40 juegos, 9 usados, 35 muescas y 23 vueltas" $ do
      let rows = setRows feedP3
          bars = concatMap setBars rows
      (length rows, length bars, length (filter setUsed bars), sum (map (length . setNotches) bars))
        `shouldBe` (22, 40, 9, 35)
      stintScale (liveSession feedP3) (liveStints feedP3) `shouldBe` 23
    it "Leclerc, tercero, lleva 11 y 12; sin los stints del 77, Bottas es el único sin salir" $ do
      [ (rowLabel r, map setTotal (setBars r)) | r <- setRows feedP3, setDriver r == "LEC" ]
        `shouldBe` [("3 LEC", [11, 12])]
      let withoutBot = feedP3 {liveStints = filter ((/= "77") . tsCar) (liveStints feedP3)}
      [ rowLabel r | r <- setRows withoutBot, null (setBars r) ] `shouldBe` ["22 BOT"]
    it "el HAR trae una respuesta por cada ruta que la página pide al cargar" $
      [ u
      | Object o <- [harJson]
      , Just (Object l) <- [KM.lookup "log" o]
      , Just (Array es) <- [KM.lookup "entries" l]
      , Object e <- foldr (:) [] es
      , Just (Object r) <- [KM.lookup "request" e]
      , Just (String u) <- [KM.lookup "url" r]
      ] `shouldBe` map ("http://localhost:3000/api/" <>) ["historical", "comparison", "drivers", "live"]

  -- Las barras del widget, con LEC de la P2 de Austin (H 1–8, S 9–11, S 12–30) y COL, que
  -- llega a la 32: fuera de carrera la escala es la vuelta más alta.
  describe "Common.TyreStrategy" $ do
    it "una fila por fila de la tabla, por posición; los que no tienen fila, al final por número" $
      map (\r -> (setPosition r, setCar r, length (setBars r))) (setRows stintTable)
        `shouldBe` [ (Just 1, "16", 3), (Just 2, "43", 1), (Just 3, "3", 0)
                   , (Nothing, "9", 1), (Nothing, "10", 1) ]

    it "fuera de carrera, la escala es la vuelta de fin más alta" $
      stintScale (Just practiceSession) stintsP2 `shouldBe` 32

    it "en carrera, el total; y nunca menos que la vuelta más alta" $ do
      stintScale (Just raceSessionFixture) stintsP2 `shouldBe` 57
      stintScale (Just raceSessionFixture {siLaps = Just (LapProgress 12 20)}) stintsP2 `shouldBe` 32

    it "sin stints, la escala es 1" $
      stintScale Nothing [] `shouldBe` 1

    it "cada tramo empieza donde acaba el anterior, en fracción de la escala" $
      map (\b -> (setStart b, setWidth b, setClass b)) (concatMap setBars (take 1 (setRows stintTable)))
        `shouldBe` [(0, 8 / 32, "hard"), (8 / 32, 3 / 32, "soft"), (11 / 32, 19 / 32, "soft")]

    it "un stint de 0 vueltas tiene ancho 0 en su sitio" $
      map (\b -> (setStart b, setWidth b)) (setBars (setRows stintTable !! 3))
        `shouldBe` [(2 / 32, 0)]

    it "el tooltip, en sus cuatro formas" $ do
      stintTitle (lapsStint "MEDIUM" 14 21) {tsAge = 2, tsNew = Just False, tsSameSet = Just True}
        `shouldBe` "MEDIUM · vueltas 14–21 (8) · usado, edad 2 · mismo juego"
      stintTitle (lapsStint "SOFT" 1 7) {tsNew = Just True, tsSameSet = Just False}
        `shouldBe` "SOFT · vueltas 1–7 (7) · nuevo, edad 0"
      stintTitle (lapsStint "INTERMEDIATE" 3 2) {tsAge = 2, tsNew = Just False, tsSameSet = Just True}
        `shouldBe` "INTERMEDIATE · desde la vuelta 3 (0) · usado, edad 2 · mismo juego"
      stintTitle (lapsStint "MEDIUM" 1 12) `shouldBe` "MEDIUM · vueltas 1–12 (12) · edad 0"

    it "el color, por compuesto; lo que no se reconoce, unknown" $
      map compoundClass ["SOFT", "MEDIUM", "HARD", "INTERMEDIATE", "WET", "UNKNOWN", "TEST_UNKNOWN"]
        `shouldBe` ["soft", "medium", "hard", "intermediate", "wet", "unknown", "unknown"]

    it "la leyenda trae una letra por cada clase que puede salir" $
      map fst compoundLegend `shouldBe` ["soft", "medium", "hard", "intermediate", "wet", "unknown"]

    it "el style de la barra, en por ciento y sin notación científica" $
      map setStyle (concatMap setBars (take 1 (setRows stintTable)) ++ setBars (setRows stintTable !! 3))
        `shouldBe` [ "left: 0.000%; width: 25.000%", "left: 25.000%; width: 9.375%"
                   , "left: 34.375%; width: 59.375%", "left: 6.250%; width: 0.000%" ]

    it "la etiqueta: posición y piloto, o solo el piloto sin fila" $
      map rowLabel (setRows stintTable) `shouldBe` ["1 LEC", "2 COL", "3 VER", "#9", "#10"]

    it "la escala: en plural, salvo una vuelta" $
      map scaleLabel [1, 32] `shouldBe` ["1 vuelta", "32 vueltas"]

    it "por juegos: una fila por fila de la tabla, con una barra por juego" $
      map (\r -> (setPosition r, setCar r, length (setBars r))) (setRows setTable)
        `shouldBe` [(Just 1, "16", 2), (Just 2, "18", 1), (Just 3, "3", 0)]

    it "un juego une sus salidas: su sitio, su ancho, su total y una muesca por parada" $
      map (\b -> (setStart b, setWidth b, setClass b, setTotal b, setUsed b, setNotches b))
          (concatMap setBars (take 1 (setRows setTable)))
        `shouldBe` [ (0, 10 / 20, "medium", 10, False, [3 / 20, 7 / 20])
                   , (10 / 20, 10 / 20, "soft", 10, False, [13 / 20]) ]

    it "el total suma la edad al montarlo, y un juego que ya venía usado va rayado" $
      let usedHard = (carStint "16" "HARD" 1 5) {tsAge = 3, tsNew = Just False}
      in map (\b -> (setTotal b, setUsed b))
             (concatMap setBars (take 1 (setRows setTable {liveStints = [usedHard]})))
           `shouldBe` [(8, True)]

    it "el tooltip: el juego y sus salidas; un juego de una salida, como el stint" $ do
      map setTitle (concatMap setBars (take 2 (setRows setTable)))
        `shouldBe` [ "MEDIUM · vueltas 1–10 (10) · nuevo, edad 0 · 3 salidas: 1–3, 4–7, 8–10"
                   , "SOFT · vueltas 11–20 (10) · nuevo, edad 0 · 2 salidas: 11–13, 14–20"
                   , "MEDIUM · vueltas 1–14 (14) · nuevo, edad 0 · 2 salidas: 1–14, 15 (0)" ]
      map setTitle (concatMap setBars (take 1 (setRows setTable {liveStints = [carStint "16" "SOFT" 1 7]})))
        `shouldBe` [stintTitle (carStint "16" "SOFT" 1 7)]

    prop "los juegos parten los stints: en orden, y solo un «mismo juego» sigue a otro" $ \flags ->
      let stints = [ (carStint "1" "SOFT" k k) {tsSameSet = f} | (k, f) <- zip [1 ..] flags ]
          sets   = tyreSets stints
      in concatMap NE.toList sets == stints
           && all (all ((== Just True) . tsSameSet) . NE.tail) sets
           && all ((/= Just True) . tsSameSet . NE.head) (drop 1 sets)

    it "el eje: cada 5 vueltas, o cada 10 si la escala pasa de 30" $ do
      map fst (lapTicks 25) `shouldBe` [0, 5, 10, 15, 20, 25]
      map fst (lapTicks 30) `shouldBe` [0, 5, 10, 15, 20, 25, 30]
      map fst (lapTicks 56) `shouldBe` [0, 10, 20, 30, 40, 50]
      map snd (lapTicks 25) `shouldBe` [0, 0.2, 0.4, 0.6, 0.8, 1]

    it "la rejilla: las marcas del eje sin los bordes de la pista" $ do
      gridLines 20 `shouldBe` [0.25, 0.5, 0.75]
      map (round . (* 30)) (gridLines 30) `shouldBe` [5, 10, 15, 20, 25 :: Int]
      map (round . (* 56)) (gridLines 56) `shouldBe` [10, 20, 30, 40, 50 :: Int]

    it "el style de un juego y de sus muescas, estas en por ciento de su barra" $ do
      let lec = concatMap setBars (take 1 (setRows setTable))
      map setStyle lec `shouldBe` ["left: 0.000%; width: 50.000%", "left: 50.000%; width: 50.000%"]
      map (map leftStyle . barNotches) lec
        `shouldBe` [["left: 30.000%", "left: 70.000%"], ["left: 30.000%"]]

    it "en una barra de ancho 0, las muescas van al principio" $
      let thin = SetBar { setStart = 0.5, setWidth = 0, setClass = "soft", setTotal = 0
                        , setUsed = False, setNotches = [0.5, 0.5], setTitle = "" }
      in barNotches thin `shouldBe` [0, 0]

    it "la muesca de una salida de 0 vueltas al final del juego cae en el borde final" $
      map barNotches (concatMap setBars (take 1 (drop 1 (setRows setTable)))) `shouldBe` [[1]]

    it "la fila sin stints dice que el coche aún no salió" $
      notOutYet `shouldBe` "aún sin salir a pista"

  -- La escalera de `/api/comparison` y `/api/drivers`, por clave. Lo guardado en la
  -- clave pedida es otra tanda que lo traído, y hay otra clave guardada, para que servir
  -- la equivocada no pueda pasar la prueba.
  describe "fastf1Step" $ do
    let valid = not . null
        cache = Map.fromList [("2026-19-Q" :: T.Text, (fetchInstant, [2 :: Int])), ("2026-19-R", (fetchInstant, [3]))]
    it "lo traído que vale se sirve fresco de FastF1 y se guarda en su clave con la hora de ahora" $
      FastF1.fastf1Step valid tyreNow "2026-19-Q" (Just [1]) cache
        `shouldBe`
          ( Just (Provenanced Fresh (Just FastF1) Nothing [1])
          , Map.insert "2026-19-Q" (tyreNow, [1]) cache )

    it "lo traído que no vale cae a lo guardado de esa clave, con su hora, y no lo pisa" $
      FastF1.fastf1Step valid tyreNow "2026-19-Q" (Just []) cache
        `shouldBe` (Just (Provenanced Cached (Just FastF1) (Just fetchInstant) [2]), cache)

    it "un fallo sirve lo guardado igual que lo que no vale" $
      FastF1.fastf1Step valid tyreNow "2026-19-Q" Nothing cache
        `shouldBe` (Just (Provenanced Cached (Just FastF1) (Just fetchInstant) [2]), cache)

    it "nunca sirve lo de otra clave: sin nada en la suya, quien llama pone el ejemplo" $
      FastF1.fastf1Step valid tyreNow "2026-18-R" Nothing cache `shouldBe` (Nothing, cache)

  -- La escalera de `/api/comparison` (2026-11-24): lo que contesta el servicio sin vuelta de
  -- nadie se sirve como tal. Lo guardado en la clave es una comparación con vueltas, para que
  -- servirlo no pueda pasar la prueba.
  describe "comparisonStep" $ do
    let good    = comparisonOf comparisonWithoutLap
        noLaps  = comparisonOf comparisonWithoutLaps
        noCars  = noLaps {lcEntries = []}
        cache   = Map.fromList [("2026-21-FP1" :: T.Text, (fetchInstant, good))]
    it "coches sin vuelta de ninguno: se sirven frescos, tal cual, y la cache no cambia" $
      Comparison.comparisonStep tyreNow "2026-21-FP1" (Just noLaps) cache
        `shouldBe` (Just (Provenanced Fresh (Just FastF1) Nothing noLaps), cache)

    it "con alguno con vuelta, se sirve fresco y se guarda, como fastf1Step" $
      Comparison.comparisonStep tyreNow "2026-21-FP1" (Just good) Map.empty
        `shouldBe` ( Just (Provenanced Fresh (Just FastF1) Nothing good)
                   , Map.fromList [("2026-21-FP1" :: T.Text, (tyreNow, good))] )

    it "sin ningún coche, cae a lo guardado de esa clave" $
      Comparison.comparisonStep tyreNow "2026-21-FP1" (Just noCars) cache
        `shouldBe` (Just (Provenanced Cached (Just FastF1) (Just fetchInstant) good), cache)

    it "un fallo cae a lo guardado, y sin nada guardado, a nada (quien llama pone el ejemplo)" $ do
      Comparison.comparisonStep tyreNow "2026-21-FP1" Nothing cache
        `shouldBe` (Just (Provenanced Cached (Just FastF1) (Just fetchInstant) good), cache)
      Comparison.comparisonStep tyreNow ("2026-21-FP1" :: T.Text) Nothing Map.empty
        `shouldBe` (Nothing, Map.empty)

  -- Segunda de las tres áreas que quedaban sin suite (queda
  -- 'Handler.OpenF1.Helper'), y la que más cruza del repo: __cinco__
  -- respuestas donde `assembleStints` cruzaba dos. De ahí que `rowsOf` tome cinco
  -- fixtures.
  --
  -- El motivo son los DNF, y la medición previa corrigió la premisa de partida
  -- antes de escribir esto. Medido sobre la sesión 11353:
  --
  --   * @\/session_result@ trae 6 DNF sobre 22 filas, y __uno de ellos (coche 23)
  --     tiene @position@__ — por eso el estado es campo propio y no la ausencia de
  --     posición.
  --   * @\/position@ publica los __22__ coches, abandonos incluidos, así que la
  --     rama de omisión de `assembleRows` __no se alcanza con dato real__ y solo la
  --     ejercita el fixture de aquí. Es la segunda vez que pasa (la del @compound@
  --     nulo, arriba, es la primera).
  --   * De los 26 nulos de la respuesta (@duration@ ×15, @gap_to_leader@ ×6,
  --     @position@ ×5) solo los de @duration@ llegan al decode, y entran como
  --     'Nothing' sin tumbarlo; los otros dos campos no se modelan.
  describe "assembleRows" $ do
    it "cruza las cinco respuestas y ordena por posición" $
      -- El orden que llega es el de `/drivers` (coche 1 primero); el que sale es
      -- por posición, así que LEC (P1) va antes que NOR (P2). Y de las dos
      -- muestras por coche de `/position` e `/intervals` se toma la última por
      -- `date`, no la primera.
      rowsOf openF1Grid positionArray intervalArray lapArray resultArray
        `shouldBe` [openF1Lec, openF1Nor]

    it "marca el DNF que sí trae posición, y la fila sigue en la tabla" $
      -- El caso medido del coche 23, y el que justifica que 'ltStatus' exista: la
      -- fila __no__ desaparece ni cambia de sitio, solo gana la marca. Sus gap e
      -- intervalo siguen siendo los de su última muestra, que es exactamente el
      -- dato engañoso que la marca contextualiza.
      rowsOf openF1Grid positionArray intervalArray lapArray resultWithDnf
        `shouldBe` [openF1Lec, openF1Nor { ltStatus = Dnf }]

    it "sirve la tabla entera como Running si `/session_result` llega vacía" $
      -- Degradado __parcial__, y es la única de las cinco respuestas cuya ausencia
      -- no pierde filas: sin clasificación no hay marcas, pero la tabla sin marcas
      -- sigue siendo la tabla. No lo decide `assembleRows` sino el `maybe Running`
      -- del cruce.
      map ltStatus (rowsOf openF1Grid positionArray intervalArray lapArray emptyArray)
        `shouldBe` [Running, Running]

    it "trata las tres banderas ausentes como Running en vez de tumbar el decode" $
      -- OpenF1 las emite siempre (22 de 22 en la 11353), así que esto protege el
      -- decode ante un cambio de contrato, no ante un dato visto. Con `.:` este
      -- fixture no decodificaría, `rowsOf` moriría en el `error` y en producción
      -- `/api/live` entera degradaría al dummy con la red viva.
      map ltStatus (rowsOf openF1Grid positionArray intervalArray lapArray resultWithoutFlagKeys)
        `shouldBe` [Running, Running]

    it "da DSQ cuando la descalificación y el abandono llegan juntos" $
      -- La prioridad de 'statusOf', que es una decisión y no un detalle: las tres
      -- banderas son independientes en el contrato y nada impide que lleguen dos.
      -- No se ha observado el caso; se fija para que no lo decida el orden de los
      -- guardas por accidente.
      map ltStatus (rowsOf openF1Grid positionArray intervalArray lapArray resultDsqAndDnf)
        `shouldBe` [Running, Dsq]

    it "da DNS al piloto que no tomó la salida" $
      -- La tercera bandera. Cero casos en las cuatro sesiones medidas, así que el
      -- fixture es la única forma de ejercitarla.
      map ltStatus (rowsOf openF1Grid positionArray intervalArray lapArray resultWithDns)
        `shouldBe` [Running, Dns]

    it "omite al piloto sin posición aunque tenga intervalo, vuelta y estado" $
      -- La rama que se creía culpable de hacer desaparecer a los abandonos, y que
      -- la medición del 2026-08-27 desmintió: `/position` publica los 22 coches. Se
      -- prueba aquí porque el dato de hoy no la alcanza y vive para la sesión __en
      -- curso__, donde un coche puede no tener posición publicada todavía.
      rowsOf openF1Grid positionOfLecOnly intervalArray lapArray resultWithDnf
        `shouldBe` [openF1Lec]

    it "devuelve [] cuando la parrilla llega vacía, aunque haya posiciones" $
      -- Simétrico del caso de 'assembleStints': la unidad de la fila es el piloto
      -- de `/drivers`, así que sin parrilla no hay nada que ensamblar. Es este []
      -- el que hace que el Context caiga a cache/dummy.
      rowsOf emptyArray positionArray intervalArray lapArray resultArray `shouldBe` []

    it "pone `-` en el gap nulo del piloto que no es líder" $
      -- La rama `gapText Null`, viva desde el 2026-08-04 y hasta ahora sin prueba. Los
      -- 6 nulos de `gap_to_leader` medidos en la 11353 son de abandonos, así que
      -- este caso y el del DNF describen la misma fila desde dos lados.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray intervalWithNullGap lapArray resultArray)
        `shouldBe` [("LEADER", "-"), ("-", "-")]

    it "trata el gap ausente igual que el nulo en vez de tumbar el arreglo" $
      -- El endurecimiento del 2026-08-27, y el sexto no-dato por esta puerta.
      -- Con `o .: \"gap_to_leader\"` este fixture __no decodifica__ y se pierde la
      -- tabla entera, no solo la celda: OpenF1 la emite hoy siempre, así que la
      -- prueba es del contrato y no de un dato visto.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray intervalWithoutGapKeys lapArray resultArray)
        `shouldBe` [("LEADER", "-"), ("-", "-")]

    it "ignora las vueltas sin cronometrar al elegir la última" $
      -- `/laps` publica `lap_duration: null` en las out/in laps, y la última vuelta
      -- del piloto no es la última fila sino la última __cronometrada__. Sin el
      -- filtro, NOR mostraría la raya de una in-lap teniendo tiempo de la anterior.
      map ltLastLap (rowsOf openF1Grid positionArray intervalArray lapWithNullDuration resultArray)
        `shouldBe` ["1:15.265", "1:16.001"]

    it "la vuelta rápida es la más corta de las cronometradas, no la última; sin ninguna, la raya" $ do
      let laps = "[" <> lap 1 1 "75.0" <> "," <> lap 1 2 "76.001" <> "," <> lap 16 1 "75.265"
                   <> "," <> lap 16 2 "null" <> "]"
      map (\r -> (ltLastLap r, ltBestLap r, ltPartBestLap r))
          (rowsOf openF1Grid positionArray intervalArray laps resultArray)
        `shouldBe` [("1:15.265", "1:15.265", ""), ("1:16.001", "1:15.000", "")]
      map ltBestLap (rowsOf openF1Grid positionArray intervalArray emptyArray resultArray)
        `shouldBe` ["-", "-"]

    it "pone `-` en la última vuelta del piloto sin ninguna cronometrada" $
      -- El coche que abandonó en la vuelta 0 (el 3 de la 11353): está en la
      -- parrilla y en `/position`, pero no tiene una sola vuelta buena.
      map ltLastLap (rowsOf openF1Grid positionArray intervalArray emptyArray resultArray)
        `shouldBe` ["-", "-"]

    -- Las seis que siguen son el caso de las sesiones sin `/intervals`, que son
    -- cuatro de las cinco del fin de semana: medido el 2026-09-12, el endpoint da
    -- 404 en las tres prácticas __y en la Qualy__, y solo la carrera lo publica.
    it "saca gap e intervalo de la clasificación cuando `/intervals` llega vacía" $
      -- Es la mitad que faltaba: `assembleRows` ya toleraba la ausencia poniendo
      -- `-`, y una tabla con dos columnas a raya es el mismo vacío con otra forma.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray emptyArray lapArray resultPractice)
        `shouldBe` [("LEADER", "-"), ("+0.166", "+0.166")]

    it "deja ganar a `/intervals` cuando sí trae datos" $
      -- La prueba que evita pasar por el motivo equivocado: el mismo fixture de
      -- prácticas daría `+0.166`, así que este `+2.310` solo puede venir de
      -- `/intervals`. Sin este caso, una regla invertida pasaría los dos.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray intervalArray lapArray resultPractice)
        `shouldBe` [("LEADER", "-"), ("+2.310", "+2.310")]

    it "toma el último tiempo no nulo del arreglo de una Qualy" $
      -- El 1 cayó en Q1 y vale su Q1; el 16 corrió las tres y vale su Q3. La
      -- diferencia es contra la __pole__ (+0.993) y no los +0.167 que OpenF1
      -- publica contra el líder de Q1, que es justo lo que se descartó.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray emptyArray lapArray resultQualy)
        `shouldBe` [("LEADER", "-"), ("+0.993", "+0.993")]

    it "pone `-` al piloto cuyo arreglo de Qualy está entero a nulos" $
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray emptyArray lapArray resultQualyAllNull)
        `shouldBe` [("LEADER", "-"), ("-", "-")]

    it "da el gap de carrera al restar tiempos totales" $
      -- En carrera solo se llega aquí si `/intervals` falló. `duration` no es una
      -- vuelta sino el tiempo total, y aun así la __resta__ sale bien: +3.857 es
      -- exactamente el `gap_to_leader` que la 11361 publica para el segundo.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray emptyArray lapArray resultRace)
        `shouldBe` [("LEADER", "-"), ("+3.857", "+3.857")]

    it "pone `-` al piloto que no tiene tiempo en la clasificación" $
      -- El coche 23 de la FP3 de hoy, con 2 vueltas y ninguna cronometrada:
      -- `duration` nulo sin ninguna bandera puesta. La fila sigue en la tabla.
      map (\r -> (ltGap r, ltInterval r))
          (rowsOf openF1Grid positionArray emptyArray lapArray resultNoTime)
        `shouldBe` [("LEADER", "-"), ("-", "-")]

  -- Vive separada de `assembleRows` porque es la única pieza del área que no cruza
  -- respuestas: entra una lista y sale otra, así que sus casos límite se escriben
  -- sin montar los cinco fixtures.
  describe "classificationGaps" $ do
    it "devuelve [] sobre una clasificación vacía" $
      classificationGaps [] `shouldBe` []

    it "deja al más rápido con las dos a `-`" $
      -- No tiene a nadie delante ni diferencia consigo mismo. En la tabla esa fila
      -- la pinta el `pos == 1` de `assembleRows`, que llega antes.
      classificationGaps [timedResult 16 (Just 92.797)]
        `shouldBe` [(16, ("-", "-"))]

    it "ordena por tiempo y no por el orden de llegada" $
      -- La lista de `/session_result` viene ordenada, pero la función no puede
      -- depender de eso: el intervalo al de delante sería el de otro piloto.
      map fst (classificationGaps
                 [ timedResult 1 (Just 92.963)
                 , timedResult 16 (Just 92.797)
                 , timedResult 4 (Just 92.986)
                 ])
        `shouldBe` [16, 1, 4]

    it "acumula la diferencia al líder y no al de delante" $
      -- Las dos columnas dicen cosas distintas, y con tres pilotos se separan: el
      -- tercero está a +0.189 del líder pero a +0.023 del segundo.
      map snd (classificationGaps
                 [ timedResult 16 (Just 92.797)
                 , timedResult 1 (Just 92.963)
                 , timedResult 4 (Just 92.986)
                 ])
        `shouldBe` [("-", "-"), ("+0.166", "+0.166"), ("+0.189", "+0.023")]

    it "da `+0.000` al empatado en vez de tratarlo como el líder" $
      map snd (classificationGaps
                 [ timedResult 16 (Just 92.797), timedResult 1 (Just 92.797) ])
        `shouldBe` [("-", "-"), ("+0.000", "+0.000")]

    it "omite al piloto sin tiempo en vez de colocarlo el primero" $
      -- Con 'Nothing' ordenando antes que cualquier 'Just', un piloto sin tiempo
      -- sería el líder y le robaría la referencia a toda la tabla.
      classificationGaps [timedResult 1 Nothing, timedResult 16 (Just 92.797)]
        `shouldBe` [(16, ("-", "-"))]

  -- La misma clave con tres formas, y las tres legítimas. Los casos de abajo son
  -- los que el decode no ve nunca en producción; los que sí se ven van por
  -- `assembleRows`, que los ejercita a través del JSON.
  describe "classificationTime" $ do
    it "toma el número tal cual" $
      classificationTime (Number 92.797) `shouldBe` Just 92.797

    it "toma el último no nulo del arreglo, no el primero ni el mínimo" $
      -- El mínimo daría 82.077 (el Q2), y lo que la clasificación enseña es el Q3.
      classificationTime (jsonArray [Number 82.612, Number 82.077, Number 81.786])
        `shouldBe` Just 81.786

    it "salta los nulos de las Q que el piloto no disputó" $
      classificationTime (jsonArray [Number 84.595, Null, Null])
        `shouldBe` Just 84.595

    it "da Nothing con el arreglo entero a nulos y con el arreglo vacío" $
      map classificationTime [jsonArray [Null, Null, Null], jsonArray []]
        `shouldBe` [Nothing, Nothing]

    it "da Nothing ante el nulo y ante cualquier forma que no sea número" $
      -- La cadena es la forma que `gap_to_leader` trae en carrera (@\"+1 LAP\"@);
      -- aquí no se ha visto, y el decode tiene que sobrevivirla igual.
      map classificationTime [Null, String "+1 LAP", Bool True]
        `shouldBe` [Nothing, Nothing, Nothing]

  describe "latestByDriver" $
    it "con dos muestras empatadas en la clave de orden, gana la que llega después" $
      -- Las series del directo entran por aquí; dos muestras del mismo coche con
      -- la misma @date@ no se distinguen por la clave, y la respuesta tiene que ser
      -- una y fija.
      latestByDriver (\(n, _, _) -> n) (\(_, k, _) -> k)
          ([(1, 5, "antes"), (16, 3, "otro"), (1, 5, "después")] :: [(Int, Int, T.Text)])
        `shouldBe` [(1, 5, "después"), (16, 3, "otro")]

  -- La otra fuente, y el reparto con OpenF1 es el contrario: allí se ensamblan cinco
  -- respuestas, aquí la tabla llega hecha. Lo que estos casos sostienen es lo poco
  -- que queda en el lado Haskell —quién puede faltar, el estado y el orden—, que es
  -- justo lo que decide si una sesión en marcha se ve o se pierde: por la decisión
  -- del 2026-09-12, un decode roto es un fallo del feed y la tabla sale de la cache.
  describe "FeedRow y feedRows" $ do
    it "mapea la tabla que emite el microservicio, con el líder tal cual viene" $
      -- El `\"LEADER\"` y el `\"-\"` los pone el microservicio, con el mismo
      -- criterio que `assembleRows`: la tabla no puede decir dos cosas distintas
      -- según de dónde venga el dato, así que aquí no se recalculan.
      fmap feedRows (tryFeedRows feedTable) `shouldBe` Right feedRowsFixture

    it "ordena por posición aunque el emisor mande la tabla desordenada" $
      -- El microservicio ya ordena. Que esta función lo repita es lo que impide que
      -- un cambio en la otra punta salga como una tabla desordenada sin error.
      fmap (map ltPosition . feedRows) (tryFeedRows feedTableUnordered)
        `shouldBe` Right [1, 2, 3]

    it "con solo posición y piloto la fila sobrevive, con lo demás en blanco" $
      -- El contrario de `Of1Driver`, que sin acrónimo tumba la parrilla entera. Aquí
      -- degradar es lo correcto porque el precio de no hacerlo es la tabla de la
      -- sesión en marcha, que es el único momento en que OpenF1 calla.
      fmap feedRows (tryFeedRows feedTableMinimal)
        `shouldBe` Right [emptyLiveRow { ltPosition = 4, ltDriver = "ANT" }]

    it "sin ltPosition no decodifica, y eso tumba la tabla entera" $
      -- Sin posición no hay fila que ordenar, que es el criterio que ya aplican
      -- `assembleRows` y el propio microservicio. El fallo tiene que ser de tabla
      -- entera: una fila descartada en silencio dejaría a un coche fuera con el
      -- feed vivo.
      tryFeedRows feedTableWithoutPosition `shouldSatisfy` isLeft

    it "sin las claves de las marcas, ltSectorMarks y ltSectorBests salen vacías" $
      fmap (map (\r -> (frSectorMarks r, frSectorBests r))) (tryFeedRows feedTableMinimal)
        `shouldBe` Right [([], [])]

    it "las marcas y los mejores de una FeedRow llegan intactos a feedRows" $
      let marks = [SectorMark "26.100" "26.300" True False, SectorMark "38.200" "" False True]
          out   = feedRows [(sectorRow "1:35.757" lapA "1:35.757" []) {frSectorMarks = marks, frSectorBests = ["26.000", "-"]}]
      in map (\r -> (ltSectorMarks r, ltSectorBests r)) out `shouldBe` [(marks, ["26.000", "-"])]

    it "una LiveTimingRow con marcas hace la ida y vuelta JSON, y una sin las claves se lee" $
      let marks = [SectorMark "26.100" "26.300" True False]
          row'  = emptyLiveRow {ltSectorMarks = marks, ltSectorBests = ["26.000"]}
          bare  = case toJSON emptyLiveRow of
                    Object o -> Object (KM.delete "ltSectorMarks" (KM.delete "ltSectorBests" o))
                    v        -> v
      in (eitherDecode (encode row'), parseEither parseJSON bare) `shouldBe` (Right row', Right emptyLiveRow)

    it "sin ltDriver tampoco, porque la fila no identificaría a nadie" $
      tryFeedRows feedTableWithoutDriver `shouldSatisfy` isLeft

    it "una sesión que no está en marcha decodifica como [], no revienta" $
      -- El `[]` es la puerta por la que la escalera baja a OpenF1: si esto fuera una
      -- excepción, sería un fallo del feed y se iría a la cache, dejando la página
      -- sin el dato real que OpenF1 sí tiene fuera de sesión.
      fmap feedRows (tryFeedRows emptyArray) `shouldBe` Right []

  describe "sectorsAddingUp" $ do
    it "da los tres sectores cuando suman la vuelta" $
      sectorsAddingUp "1:35.757" lapA `shouldBe` Just lapA

    it "no los da si no suman, si falta uno, si no se leen o si la vuelta no tiene tiempo" $
      map (uncurry sectorsAddingUp)
        [ ("1:35.857", lapA)
        , ("1:35.757", ["34.379", "46.499"])
        , ("1:35.757", ["34.379", "46.499", "-"])
        , ("-", lapA)
        ]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing]

    it "acepta una milésima de redondeo, y dos ya no" $
      map (`sectorsAddingUp` lapA) ["1:35.758", "1:35.756", "1:35.759"]
        `shouldBe` [Just lapA, Just lapA, Nothing]

    it "no da por buena una foto con el S1 de la vuelta siguiente, aunque sume casi la vuelta" $
      -- Medido en la carrera del 2026-10-04: el 63 con 1:49.122, su S1 de verdad 28.133.
      sectorsAddingUp "1:49.122" ["28.174", "37.060", "43.929"] `shouldBe` Nothing

  describe "rememberEnd y withEndedAgo" $ do
    let t0 = UTCTime (fromGregorian 2026 11 8) 66000
        at s = addUTCTime s t0
        tableIn info st = liveTableFixture {liveSession = Just info {siState = flip StateReading Heard <$> st}}
        race = tableIn raceSessionFixture
        other = tableIn raceSessionFixture {siName = "Sprint"}
        bare = liveTableFixture {liveSession = Nothing}
        served now memory table = liveEndedAgo (withEndedAgo now memory table)
        steps = scanl (\m (now, t) -> rememberEnd now t m) emptyEndMemory
        started = rememberEnd t0 (race (Just SessionStarted)) emptyEndMemory
        chequered = rememberEnd t0 (race (Just SessionChequered)) started
        again = rememberEnd (at 40) (race (Just SessionChequered)) chequered
        q2 = rememberEnd (at 60) (race (Just SessionStarted)) again

    it "mientras rueda no hay fin" $
      served t0 started (race (Just SessionStarted)) `shouldBe` Nothing

    it "la bandera a cuadros apunta su instante" $
      served (at 30) chequered (race (Just SessionChequered)) `shouldBe` Just 30

    it "otra bandera no mueve el instante de la primera" $
      served (at 40) again (race (Just SessionChequered)) `shouldBe` Just 40

    it "el arranque de la parte siguiente lo borra" $
      served (at 70) q2 (race (Just SessionStarted)) `shouldBe` Nothing

    it "Finalised sin bandera antes apunta su instante" $
      served (at 100) (rememberEnd (at 90) (race (Just SessionFinalised)) q2) (race (Just SessionFinalised))
        `shouldBe` Just 10

    it "otra sesión empieza de cero" $ do
      let moved = rememberEnd (at 50) (other (Just SessionStarted)) chequered
      served (at 60) moved (other (Just SessionStarted)) `shouldBe` Nothing
      served (at 60) moved (race (Just SessionChequered)) `shouldBe` Nothing

    it "una tabla sin sesión no la cambia y sale sin fin" $ do
      rememberEnd (at 50) bare chequered `shouldBe` chequered
      served (at 50) chequered bare `shouldBe` Nothing

    it "un estado que no es ni fin ni arranque no la cambia" $
      last (steps [(t0, race (Just SessionChequered)), (at 20, race Nothing), (at 25, race (Just SessionInactive))])
        `shouldBe` chequered

    it "un Finalised derivado no apunta, y tras un reinicio con la sesión acabada no hay fin" $ do
      let derived = flip StateReading Derived
          derivedRace st = liveTableFixture {liveSession = Just raceSessionFixture {siState = Just (derived st)}}
          memory = rememberEnd (at 50) (derivedRace SessionFinalised) emptyEndMemory
      emEndedAt memory `shouldBe` Nothing
      served (at 60) memory (derivedRace SessionFinalised) `shouldBe` Nothing
      emEndedAt (rememberEnd (at 70) (derivedRace SessionChequered) chequered) `shouldBe` Just t0

    it "una visita a una sesión pasada no cambia la memoria del fin" $
      silentService $ \cfg -> do
        env <- mkEnv cfg
        let key = SessionKey 2026 21 Practice3
        atomically $ do
          writeTVar (envSessionEnd env) chequered
          writeTVar (envPastCache env) (Map.singleton key (t0, Feed, other (Just SessionChequered)))
        result <- LiveContext.getPastTiming env key
        readTVarIO (envSessionEnd env) `shouldReturn` chequered
        case result of
          Served r -> liveEndedAgo (pvBody r) `shouldBe` Nothing
          Refused _ -> expectationFailure "la sesión guardada debe servirse"

  describe "rememberSectors y withLapSectors" $ do
    it "la fila del feed lleva los de su última vuelta solo si suman" $
      map ltLastSectors (feedRows [sectorRow "1:35.757" lapA "1:35.757" [], sectorRow "1:35.857" lapA "1:35.757" []])
        `shouldBe` [lapA, []]

    it "la mejor lleva sus sectores aunque la última ya sea otra" $
      bestSectorsAfter [[sectorRow "1:35.757" lapA "1:35.757" []], [sectorRow "1:36.000" lapB "1:35.757" []]]
        `shouldBe` [lapA]

    it "si borran la mejor, la nueva mejor sale con los suyos" $
      -- Medido en seis grabaciones: una mejor deja de valer de 0 a 3 veces por sesión.
      bestSectorsAfter
        [ [sectorRow "1:36.000" lapB "1:36.000" []]
        , [sectorRow "1:35.757" lapA "1:35.757" []]
        , [sectorRow "1:37.000" [] "1:36.000" []]
        ]
        `shouldBe` [lapB]

    it "una mejor que no se vio en ninguna foto sale sin sectores" $
      bestSectorsAfter [[sectorRow "1:36.000" lapB "1:34.000" []]] `shouldBe` [[]]

    it "la última, si la foto no trae los suyos, sale con los de una foto anterior" $
      -- En la segunda foto los sectores ya no suman la vuelta: son de otra.
      lastSectorsAfter [[sectorRow "1:35.757" lapA "1:35.757" []], [sectorRow "1:35.757" lapB "1:35.757" []]]
        `shouldBe` [lapA]

    it "la última que no se vio entera en ninguna foto sale sin sectores" $
      lastSectorsAfter [[sectorRow "1:35.757" lapB "1:35.757" []]] `shouldBe` [[]]

    it "la última con los suyos en la foto se queda con los de la foto" $
      lastSectorsAfter [[sectorRow "1:36.000" lapB "1:35.757" []]] `shouldBe` [lapB]

    it "la mejor de cada parte, cada una con los suyos" $
      map ltPartBestSectors (servedAfter [[sectorRow "1:35.757" lapA "1:35.757" []], [sectorRow "1:36.000" lapB "1:35.757" ["1:35.757", "1:36.000", "-"]]])
        `shouldBe` [[lapA, lapB, []]]

    it "otra sesión empieza de cero, y una foto sin sesión no la cambia" $ do
      let seen = rememberSectors (FeedLive (Just sectorSession) [sectorRow "1:35.757" lapA "1:35.757" []] []) emptySectorMemory
          other = sectorSession { fsName = "Race" }
          served memory = map ltBestSectors (liveRows (withLapSectors memory (LiveTable Nothing (feedRows [sectorRow "1:37.000" [] "1:35.757" []]) [] NextUnknown Nothing)))
      served (rememberSectors (FeedLive Nothing [] []) seen) `shouldBe` [lapA]
      served (rememberSectors (FeedLive (Just other) [] []) seen) `shouldBe` [[]]

    prop "la mejor lleva los sectores de la última foto válida con su tiempo, o ninguno" $
      \laps -> not (null laps) ==>
        let photo (a, b, c, valid) =
              let ms = map (\(Positive x) -> 20000 + x `mod` 40000) [a, b, c]
                  total = sum ms
                  shown = map (formatLap . (/ 1000) . fromIntegral) (if valid then ms else take 2 ms ++ [ms !! 2 + 1000])
               in (total, valid, shown)
            photos = map photo (laps :: [(Positive Int, Positive Int, Positive Int, Bool)])
            best = minimum [t | (t, _, _) <- photos]
            text = formatLap . (/ 1000) . fromIntegral
            rows = [ [sectorRow (text t) shown (text best) []] | (t, _, shown) <- photos ]
            expected = case [shown | (t, True, shown) <- photos, t == best] of
              [] -> []
              xs -> last xs
         in bestSectorsAfter rows === [expected]

  describe "feedStatus" $ do
    it "lee los cuatro nombres tal cual los emite el microservicio" $
      map feedStatus ["Running", "Dnf", "Dns", "Dsq"]
        `shouldBe` [Running, Dnf, Dns, Dsq]

    it "tolera espacios y mayúsculas, como el resto de lo que llega por cable" $
      map feedStatus ["  dnf ", "DSQ"] `shouldBe` [Dnf, Dsq]

    it "lo que no reconoce entra como Running, y ésa es la decisión" $
      -- Inventar un abandono haría creer en un incidente que nadie reportó, y
      -- tirar la fila perdería un coche que sí está en pista. `Running` significa
      -- «no consta que abandonara», igual que en `statusOf`.
      map feedStatus ["", "  ", "Retired", "InPit"]
        `shouldBe` [Running, Running, Running, Running]

  -- La P2 de Qatar (2026-11-27, inicio 17:00 UTC): las horas de la serie, la bandera y el
  -- aviso de la P1 son los de su grabación; el de la F2 y el que no tiene hora, añadidos.
  -- La foto aún trae un aviso y el Finalised de la P1.
  describe "feedRaceControl y sessionFinalised" $ do
    let p2 = either error id (trySession feedSessionQatarP2)
        p2Open = p2 { fsStatusSeries = filter ((< "2026-11-27T17") . fstUtc) (fsStatusSeries p2) }
        messages = map rcMessage . feedRaceControl

    it "lee los diez campos de cada aviso y la serie de estados" $ do
      map (\m -> (frcFlag m, frcScope m, frcSector m, frcCar m, frcLap m)) (fsRaceControl p2)
        `shouldBe` [ ("DOUBLE YELLOW", "Sector", Just 7, "", Nothing), ("", "", Nothing, "", Nothing)
                   , ("CHEQUERED", "Track", Nothing, "", Just 26), ("", "", Nothing, "", Nothing)
                   , ("", "", Nothing, "", Nothing) ]
      map fstStatus (fsStatusSeries p2) `shouldBe` ["Finalised", "Started", "Finished", "Finalised"]

    it "sin las dos claves, las dos listas vacías" $
      fmap (\fs -> (fsRaceControl fs, fsStatusSeries fs)) (trySession "{}") `shouldBe` Right ([], [])

    it "el Finalised es el primero desde el inicio, no el de la sesión anterior" $
      sessionFinalised p2 `shouldBe` parseFeedInstant "2026-11-27T18:21:51.878Z"

    it "sin Finalised propio, o sin hora de inicio, no hay final" $ do
      sessionFinalised p2Open `shouldBe` Nothing
      sessionFinalised p2 { fsStartDate = Nothing } `shouldBe` Nothing

    it "deja los de la sesión: desde 30 min antes del inicio hasta el Finalised" $ do
      messages p2 `shouldBe` ["RISK OF RAIN FOR F1 FREE PRACTICE 2 IS 0%", "CHEQUERED FLAG"]
      map rcAt (feedRaceControl p2) `shouldBe` [1795797900, 1795803180]

    it "sin Finalised, también los de después; el aviso sin hora legible, nunca" $
      messages p2Open
        `shouldBe` ["RISK OF RAIN FOR F1 FREE PRACTICE 2 IS 0%", "CHEQUERED FLAG", "RISK OF RAIN FOR F2 QUALIFYING IS 0%"]

    it "sin hora de inicio, ninguno" $
      feedRaceControl p2 { fsGmtOffset = Nothing } `shouldBe` []

  -- La Q de Brasil (2026-11-07, inicio 15:00 local, 18:00 UTC): la radio de las 17:55:48
  -- es la de la grabación; la de las 14:25:39, de antes de la ventana, añadida.
  describe "feedRadio" $ do
    let q = either error id (trySession feedSessionBrazilQuali)
        albonAt = floor (utcTimeToPOSIXSeconds (UTCTime (fromGregorian 2026 11 7) (17 * 3600 + 55 * 60 + 48)))

    it "lee utc, car y url de cada radio" $
      map (\r -> (frdUtc r, frdCar r)) (fsRadio q)
        `shouldBe` [("2026-11-07T14:25:39", "1"), ("2026-11-07T17:55:48", "23")]

    it "sin siRadio, ninguna" $
      fmap fsRadio (trySession "{}") `shouldBe` Right []

    it "deja solo las de la ventana de la sesión" $
      feedRadio q
        `shouldBe` [ RadioMessage
                       { rmAt = albonAt, rmCar = "23"
                       , rmUrl = "https://livetiming.formula1.com/static/2026/2026-11-08_São_Paulo_Grand_Prix/2026-11-07_Qualifying/TeamRadio/ALB_23_20261107_145514.mp3" } ]

    it "sin hora de inicio, ninguna" $
      feedRadio q { fsStartDate = Nothing } `shouldBe` []

  describe "Common.Radio.sessionRadio" $ do
    let start = 1795795200
        end   = start + 3600
        radio at = RadioMessage {rmAt = at, rmCar = "23", rmUrl = ""}
        ats = map rmAt

    it "entra desde 30 min antes del inicio hasta el final, los dos bordes incluidos" $
      ats (sessionRadio (Just start) (Just end) (map radio [start - 1801, start - 1800, end, end + 1]))
        `shouldBe` [start - 1800, end]

    it "sin hora de inicio, ninguna" $
      sessionRadio Nothing (Just end) (map radio [start, end]) `shouldBe` []

  describe "Common.Radio.shownRadio" $ do
    let radio car at = RadioMessage {rmAt = at, rmCar = car, rmUrl = ""}
        a = radio "1" 100
        b = radio "2" 200
        c = radio "3" 200

    it "sin corte: lo más nuevo arriba; a la misma hora, arriba la que llegó después" $
      shownRadio Nothing [a, b, c] `shouldBe` [c, b, a]

    it "con corte, solo hasta él" $
      shownRadio (Just 150) [a, b, c] `shouldBe` [a]

    it "el corte es inclusivo" $
      shownRadio (Just 200) [a, b, c] `shouldBe` [c, b, a]

    it "lista vacía" $
      shownRadio Nothing [] `shouldBe` []

  -- La respuesta de /fastf1/race-control para la P2 de Qatar 2026: el inicio, cinco
  -- estados y tres avisos son los de FastF1; el de antes de la ventana y el de después
  -- del Finalised, añadidos.
  describe "pastRaceControl" $ do
    let past = either error id (eitherDecodeStrict fastF1RaceControlJson) :: FastF1RaceControl
        messages = map rcMessage . pastRaceControl

    it "lee el inicio, la serie de estados y los diez campos de cada aviso" $ do
      prcStart past `shouldBe` "2026-11-27T17:00:00"
      map fstStatus (prcStatuses past) `shouldBe` ["Started", "Aborted", "Finished", "Finalised", "Ends"]
      map (\m -> (frcFlag m, frcScope m, frcSector m, frcLap m, frcMode m)) (prcMessages past)
        `shouldBe` [ ("", "", Nothing, Nothing, ""), ("", "", Nothing, Nothing, "")
                   , ("DOUBLE YELLOW", "Sector", Just 10, Nothing, "")
                   , ("CLEAR", "Sector", Just 3, Nothing, ""), ("", "", Nothing, Nothing, "") ]

    it "deja los de la sesión: desde 30 min antes del inicio hasta el Finalised" $ do
      messages past
        `shouldBe` [ "PINK HEAD PADDING MATERIAL MUST BE USED", "DOUBLE YELLOW IN TRACK SECTOR 10"
                   , "CLEAR IN TRACK SECTOR 3" ]
      map rcAt (pastRaceControl past) `shouldBe` [1795797901, 1795800644, 1795803674]

    it "sin Finalised en la serie, también los de después" $
      length (pastRaceControl past { prcStatuses = take 3 (prcStatuses past) }) `shouldBe` 4

    it "sin inicio legible, ninguno" $ do
      pastRaceControl past { prcStart = "" } `shouldBe` []
      pastRaceControl past { prcStart = "27/11/2026" } `shouldBe` []

    it "la misma ventana que el directo con el mismo inicio, serie y avisos" $
      let p2 = either error id (trySession feedSessionQatarP2)
       in pastRaceControl (FastF1RaceControl "2026-11-27T17:00:00" (fsStatusSeries p2) (fsRaceControl p2))
            `shouldBe` feedRaceControl p2

  -- Las dos primeras muestras de /fastf1/weather de la P2 de Qatar 2026, y una sin hora.
  describe "pastWeather y el tiempo del feed" $ do
    it "da cada muestra con su hora y sus siete datos; la de hora ilegible, no" $
      fmap pastWeather (eitherDecodeStrict fastF1WeatherJson)
        `shouldBe` Right [Weather 1795797928 qatarReading1, Weather 1795797988 qatarReading2]

    it "una muestra sin datos los da Nothing, no la descarta" $
      fmap pastWeather (eitherDecodeStrict "{\"samples\":[{\"utc\":\"2026-11-27T16:45:28\"}]}")
        `shouldBe` Right [Weather 1795797928 (WeatherReading Nothing Nothing Nothing Nothing Nothing Nothing Nothing)]

    it "sin la clave samples, la respuesta no se entiende" $
      isLeft (eitherDecodeStrict "{}" :: Either String FastF1Weather) `shouldBe` True

    it "la foto trae la última lectura; sin ella o nula, Nothing" $ do
      fmap (fmap feedReading . fsWeather) (trySession "{\"siWeather\":{\"air_temp\":24.8,\"track_temp\":28.2,\
        \\"humidity\":69.1,\"pressure\":1017.7,\"wind_speed\":0.3,\"wind_direction\":274,\"rainfall\":false}}")
        `shouldBe` Right (Just qatarReading1)
      fmap fsWeather (trySession "{}") `shouldBe` Right Nothing
      fmap fsWeather (trySession "{\"siWeather\":null}") `shouldBe` Right Nothing

  -- La P2 de Qatar 2026 (inicio 17:00 UTC, Finalised 18:21:51) con sus dos primeras lecturas.
  describe "rememberWeather" $ do
    let p2 = either error id (trySession feedSessionQatarP2)
        with r = p2 {fsWeather = Just (FeedWeather r)}
        at h m = addUTCTime (fromIntegral (h * 3600 + m * 60 :: Int)) (UTCTime (fromGregorian 2026 11 27) 0)
        second h m = 1795737600 + h * 3600 + m * 60
        photos = foldl (\hist (t, fs) -> rememberWeather t fs hist) emptyWeatherHistory

    it "la primera lectura de la sesión entra con la hora de la foto" $
      photos [(at 17 10, with qatarReading1)]
        `shouldBe` WeatherHistory (Just (at 17 0)) [Weather (second 17 10) qatarReading1]

    it "la misma lectura en otra foto no entra; una distinta, sí" $
      whSamples (photos [ (at 17 10, with qatarReading1), (at 17 10, with qatarReading1)
                        , (at 17 11, with qatarReading2), (at 17 12, with qatarReading1) ])
        `shouldBe` [ Weather (second 17 10) qatarReading1, Weather (second 17 11) qatarReading2
                   , Weather (second 17 12) qatarReading1 ]

    it "desde 30 min antes del inicio y hasta el Finalised, no fuera" $
      whSamples (photos [ (at 16 29, with qatarReading1), (at 16 30, with qatarReading2)
                        , (at 18 21, with qatarReading1), (at 18 22, with qatarReading2) ])
        `shouldBe` [Weather (second 16 30) qatarReading2, Weather (second 18 21) qatarReading1]

    it "una foto de otra sesión empieza la historia de cero" $ do
      let next = (with qatarReading2) {fsStartDate = Just "2026-11-28T20:30:00"}
      photos [(at 17 10, with qatarReading1), (addUTCTime 86400 (at 17 10), next)]
        `shouldBe` WeatherHistory (Just (addUTCTime 86400 (at 17 30)))
                                  [Weather (second 17 10 + 86400) qatarReading2]

    it "sin lectura, con una lectura vacía o sin hora de inicio no entra nada" $ do
      photos [(at 17 10, p2)] `shouldBe` WeatherHistory (Just (at 17 0)) []
      photos [(at 17 10, with (WeatherReading Nothing Nothing Nothing Nothing Nothing Nothing Nothing))]
        `shouldBe` WeatherHistory (Just (at 17 0)) []
      photos [(at 17 10, (with qatarReading1) {fsGmtOffset = Nothing})]
        `shouldBe` emptyWeatherHistory

    it "una foto sin hora de inicio no borra lo guardado" $
      photos [(at 17 10, with qatarReading1), (at 17 11, (with qatarReading2) {fsGmtOffset = Nothing})]
        `shouldBe` WeatherHistory (Just (at 17 0)) [Weather (second 17 10) qatarReading1]

    prop "las horas no bajan y no hay dos lecturas iguales seguidas" $
      \steps ->
        let times = scanl1 (+) (map (getNonNegative . fst) (steps :: [(NonNegative Int, Bool)]))
            snaps = [ (addUTCTime (fromIntegral dt) (at 16 30), with (if b then qatarReading1 else qatarReading2))
                    | (dt, (_, b)) <- zip times steps ]
            samples = whSamples (photos snaps)
         in and (zipWith (\a b -> weAt a <= weAt b && weReading a /= weReading b) samples (drop 1 samples))

  describe "el tiempo en disco" $ do
    let p2 = either error id (trySession feedSessionQatarP2)
        with r = p2 {fsWeather = Just (FeedWeather r)}
        at h m = addUTCTime (fromIntegral (h * 3600 + m * 60 :: Int)) (UTCTime (fromGregorian 2026 11 27) 0)
        second h m = 1795737600 + h * 3600 + m * 60
        first = Weather (second 17 10) qatarReading1
        other = Weather (second 17 11) qatarReading2

    it "un fichero por sesión, con su instante de inicio en el nombre" $
      weatherFile (at 17 0) `shouldBe` "2026-11-27T17-00-00.jsonl"

    it "cada lectura es una línea que se lee de vuelta" $
      readWeatherLines (foldMap weatherLine [first, other]) `shouldBe` (0, [first, other])

    it "la última línea a medias, la de un corte al escribir, se salta y se cuenta" $
      readWeatherLines (weatherLine first <> BC.take 20 (weatherLine other)) `shouldBe` (1, [first])

    it "dos escritores con la misma lectura a segundos de distancia dejan una sola" $
      readWeatherLines (foldMap weatherLine [first, first {weAt = weAt first + 3}, other, other {weAt = weAt other + 2}])
        `shouldBe` (0, [first, other])

    it "las líneas fuera de orden salen ordenadas por su hora" $
      readWeatherLines (foldMap weatherLine [other, first]) `shouldBe` (0, [first, other])

    it "una línea rota en medio y la última a medias cuentan dos, y las buenas salen" $
      readWeatherLines (weatherLine first <> "{no es json\n" <> weatherLine other <> BC.take 20 (weatherLine first))
        `shouldBe` (2, [first, other])

    it "una lectura que vuelve tras otra distinta se conserva" $ do
      let again = first {weAt = weAt first + 120}
      readWeatherLines (foldMap weatherLine [first, other, again]) `shouldBe` (0, [first, other, again])

    it "una línea vacía, en medio o al final, no cuenta como saltada" $
      readWeatherLines (weatherLine first <> "\n" <> weatherLine other) `shouldBe` (0, [first, other])

    it "se añade lo que creció en la misma sesión, y todo si la sesión cambió" $ do
      let once = WeatherHistory (Just (at 17 0)) [first]
          twice = WeatherHistory (Just (at 17 0)) [first, other]
          tomorrow = WeatherHistory (Just (at 41 0)) [other]
      addedSamples once twice `shouldBe` [other]
      addedSamples twice twice `shouldBe` []
      addedSamples once tomorrow `shouldBe` [other]

    it "tras un reinicio sigue donde se quedó, sin repetir la última lectura" $
      withWeatherDir $ \dir -> silentService $ \cfg0 -> do
        let cfg = cfg0 {cfgWeatherDir = dir}
            expected = [first, other, Weather (second 17 13) qatarReading1]
        running <- mkEnv cfg
        LiveContext.keepWeather running (at 17 10) (with qatarReading1)
        LiveContext.keepWeather running (at 17 11) (with qatarReading2)
        restarted <- mkEnv cfg
        LiveContext.keepWeather restarted (at 17 12) (with qatarReading2)
        LiveContext.keepWeather restarted (at 17 13) (with qatarReading1)
        whSamples <$> readTVarIO (envWeather restarted) `shouldReturn` expected
        BS.readFile (dir </> weatherFile (at 17 0)) `shouldReturn` foldMap weatherLine expected

    it "tras una línea a medias, la siguiente lectura se guarda entera" $
      withWeatherDir $ \dir -> silentService $ \cfg0 -> do
        let file = dir </> weatherFile (at 17 0)
        createDirectory dir
        BS.writeFile file (weatherLine first <> BC.take 20 (weatherLine other))
        restarted <- mkEnv cfg0 {cfgWeatherDir = dir}
        LiveContext.keepWeather restarted (at 17 11) (with qatarReading2)
        BS.readFile file
          `shouldReturn` (weatherLine first <> BC.take 20 (weatherLine other) <> "\n" <> weatherLine other)

    it "sin directorio guarda en memoria y no escribe donde corre" $
      silentService $ \cfg -> do
        memoryOnly <- mkEnv cfg
        LiveContext.keepWeather memoryOnly (at 17 10) (with qatarReading1)
        whSamples <$> readTVarIO (envWeather memoryOnly) `shouldReturn` [first]
        doesFileExist (weatherFile (at 17 0)) `shouldReturn` False

  describe "las radios en disco" $ do
    let p2 = either error id (trySession feedSessionQatarP2)
        at h m = addUTCTime (fromIntegral (h * 3600 + m * 60 :: Int)) (UTCTime (fromGregorian 2026 11 27) 0)
        radio s car url = RadioMessage {rmAt = 1795737600 + 17 * 3600 + s, rmCar = car, rmUrl = url}
        a = radio 10 "1" "TeamRadio/a.mp3"
        b = radio 20 "4" "TeamRadio/b.mp3"
        c = radio 30 "81" "TeamRadio/c.mp3"

    it "sin nada guardado, faltan todas, en su orden" $
      newRadio [] [a, b, c] `shouldBe` [a, b, c]

    it "sin nada que llega, no falta ninguna" $
      newRadio [a, b] [] `shouldBe` []

    it "con solapes, solo las que no estaban, y una repetida en lo que llega, una vez" $
      newRadio [a, b] [b, c, a, c] `shouldBe` [c]

    it "la misma hora con otro audio es otra radio, y el mismo audio a otra hora también" $
      newRadio [a] [a {rmUrl = "TeamRadio/otra.mp3"}, a {rmAt = rmAt a + 1}, a {rmCar = "99"}]
        `shouldBe` [a {rmUrl = "TeamRadio/otra.mp3"}, a {rmAt = rmAt a + 1}]

    it "el fichero de una sesión pasada lo nombra su hora de Jolpica; sin ronda o sin sesión, ninguno" $
      ( radioFileOf (SessionKey 2026 20 Race) [saoPaulo]
      , radioFileOf (SessionKey 2026 20 Qualifying) [miami, saoPaulo]
      , radioFileOf (SessionKey 2026 21 Race) [saoPaulo]
      , radioFileOf (SessionKey 2026 20 Practice2) [saoPaulo] )
        `shouldBe` (Just "2026-11-08T17-00-00.jsonl", Just "2026-11-07T18-00-00.jsonl", Nothing, Nothing)

    it "cada radio es una línea que se lee de vuelta, en el orden del fichero" $
      readRadioLines (foldMap radioLine [c, a, b]) `shouldBe` (0, [c, a, b])

    it "la última línea a medias, la de un corte al escribir, se salta y se cuenta" $
      readRadioLines (radioLine a <> BC.take 20 (radioLine b)) `shouldBe` (1, [a])

    it "tras un reinicio añade solo las nuevas, y tras una línea a medias la cierra" $
      withWeatherDir $ \dir -> silentService $ \cfg0 -> do
        let cfg = cfg0 {cfgWeatherDir = dir}
            file = dir </> "radio" </> weatherFile (at 17 0)
        running <- mkEnv cfg
        LiveContext.keepRadio running p2 [] [a]
        LiveContext.keepRadio running p2 [a] [a, b]
        BS.appendFile file (BC.take 20 (radioLine c))
        restarted <- mkEnv cfg
        LiveContext.keepRadio restarted p2 [] [a, b, c]
        BS.readFile file
          `shouldReturn` (foldMap radioLine [a, b] <> BC.take 20 (radioLine c) <> "\n" <> radioLine c)

    it "sin directorio no escribe donde corre" $
      silentService $ \cfg -> do
        memoryOnly <- mkEnv cfg
        LiveContext.keepRadio memoryOnly p2 [] [a]
        doesFileExist ("radio" </> weatherFile (at 17 0)) `shouldReturn` False

  -- Lo que da /fastf1/radio de la Q de Brasil: la radio de Albon de las 17:55:48 y una
  -- sin hora.
  describe "las radios del archivo" $ do
    let albonUrl = "https://livetiming.formula1.com/static/2026/2026-11-08_São_Paulo_Grand_Prix/2026-11-07_Qualifying/TeamRadio/ALB_23_20261107_145514.mp3"
        archive = TE.encodeUtf8 $ T.concat
          [ "[{\"utc\": \"2026-11-07T17:55:48\", \"car\": \"23\", \"url\": \"", albonUrl, "\"},"
          , " {\"utc\": \"\", \"car\": \"1\", \"url\": \"https://livetiming.formula1.com/static/x.mp3\"}]" ]
        albon = RadioMessage
          { rmAt = floor (utcTimeToPOSIXSeconds (UTCTime (fromGregorian 2026 11 7) (17 * 3600 + 55 * 60 + 48)))
          , rmCar = "23", rmUrl = albonUrl }

    it "el JSON del archivo da sus radios, y la que no trae hora se descarta" $
      fmap pastRadio (eitherDecodeStrict archive) `shouldBe` Right [albon]

    it "con algo en disco sirve el disco; con el disco vacío, el archivo" $
      (storedRadio [albon], storedRadio []) `shouldBe` (Just [albon], Nothing)

  -- Los fixtures de este bloque son el tema de información de sesión REAL de las
  -- dos grabaciones —la carrera 11369 y la clasificación 11365—, no una forma
  -- inventada. Es lo que evita probar contra lo que creemos que el feed manda.
  describe "FeedSession y feedSession" $ do
    it "mapea la sesión de una carrera, con su circuito, sus vueltas y su reloj" $
      fmap (feedSession raceServedAt) (trySession feedSessionRace)
        `shouldBe` Right
          SessionInfo
            { siType    = "Race"
            , siName    = "Race"
            , siMeeting = "Spanish Grand Prix"
            , siCircuit = Just "Madring"
            , siGmtOffset = Nothing
            , siState   = Just (StateReading SessionStarted Heard)
            , siLaps    = Just (LapProgress 12 57)
              -- Publicado a las 13:04:05.01 con 01:59:59 por delante y servido a
              -- las 13:34:05: han pasado 1799,99 s, o sea 1799 segundos enteros, y
              -- quedan 5400. El centésimo es del instante REAL de la grabación, y
              -- es lo que hace que la cuenta no sea la media hora redonda.
            , siClock   = Just (SessionClock 5400 True)
            , siPart    = Nothing
            , siTrack   = Nothing
            , siCountdown = Nothing
            , siStart   = Nothing
            , siEntries = []
            , siCutOffTime = Nothing
            }

    it "el desfase del feed pasa a segundos, y sin él no hay desfase" $
      map
        (\off -> siGmtOffset (feedSession raceServedAt ((malaysiaQuali "" "Started") {fsGmtOffset = off})))
        [Just "08:00:00", Just "-04:00:00", Nothing]
        `shouldBe` [Just 28800, Just (-14400), Nothing]

    it "una clasificación no cuenta vueltas, y eso no es un fallo" $
      -- Medido: el tema que las publica manda 57 mensajes en la carrera 11369 y
      -- NINGUNO en la clasificación 11365. Son cuatro de las cinco sesiones de un
      -- fin de semana, así que la ausencia es el caso normal.
      fmap (siLaps . feedSession raceServedAt) (trySession feedSessionQualy)
        `shouldBe` Right Nothing

    it "un estado que no se reconoce conserva su texto, para poder verlo" $
      -- Lo que distingue a esto de `originFrom`, que tira lo irreconocible: aquel
      -- valor lo pone nuestro backend y éste lo pone el feed, que puede estrenar un
      -- estado sin avisar. Guardarlo es lo que permite saber CUÁL llegó.
      fmap (siState . feedSession raceServedAt) (trySession feedSessionAborted)
        `shouldBe` Right (Just (StateReading (SessionUnknown "Aborted") Heard))

    it "sin ningún campo decodifica igual, con todo en blanco" $
      -- Al contrario que `FeedRow`, aquí no hay campo del que dependan los demás.
      -- El estado sale en `Just` aun así: el feed que calla dice la cadena vacía, y
      -- eso es un estado desconocido, no un estado ausente. El hueco del tipo es
      -- para quien no publica estado ninguno.
      fmap (feedSession raceServedAt) (trySession "{}")
        `shouldBe` Right
          SessionInfo
            { siType    = ""
            , siName    = ""
            , siMeeting = ""
            , siCircuit = Nothing
            , siGmtOffset = Nothing
            , siState   = Just (StateReading (SessionUnknown "") Heard)
            , siLaps    = Nothing
            , siClock   = Nothing
            , siPart    = Nothing
            , siTrack   = Nothing
            , siCountdown = Nothing
            , siStart   = Nothing
            , siEntries = []
            , siCutOffTime = Nothing
            }

    it "una vuelta sin su total no es medio progreso: es ninguno" $
      -- Los dos juntos son un solo hecho. «Vuelta 12» sin total no dice por dónde
      -- va la sesión, así que no hay nada que enseñar.
      fmap lapProgress (trySession feedSessionLapNoTotal) `shouldBe` Right Nothing

  describe "sessionClock" $ do
    it "el reloj que corre descuenta lo transcurrido desde que se publicó" $
      -- EL caso que motiva toda esta función, y está medido: en la carrera 11369 el
      -- feed publicó su reloj DOS veces, la última a los seis minutos. Servido
      -- crudo, diría «quedan 1 h 59 min» durante las dos horas siguientes.
      fmap (sessionClock raceServedAt) (trySession feedSessionRace)
        `shouldBe` Right (Just (SessionClock 5400 True))

    it "el reloj parado no se toca, sea cuando sea que se sirva" $
      -- `Extrapolating: false` es lo que el feed emite antes de arrancar y al
      -- cerrar cada segmento. Descontarle nada sería inventar.
      fmap (sessionClock raceServedAt) (trySession feedSessionFrozen)
        `shouldBe` Right (Just (SessionClock 7200 False))

    it "sin la marca se trata como parado, que es lo observado" $
      -- Decidido el 2026-09-14. Los dos únicos mensajes medidos sin la marca eran
      -- el arranque de un segmento, con el reloj todavía quieto. Y su modo de fallo
      -- —un reloj que no se mueve— se ve antes que el contrario.
      fmap (sessionClock raceServedAt) (trySession feedSessionNoMark)
        `shouldBe` Right (Just (SessionClock 900 False))

    it "corriendo pero sin saber desde cuándo, no hay reloj que servir" $
      -- Servir el número sin corregir afirmaría que quedan exactamente esos
      -- segundos, y es justo la afirmación que no se sostiene.
      fmap (sessionClock raceServedAt) (trySession feedSessionRunningNoUtc)
        `shouldBe` Right Nothing

    it "una foto muy posterior deja el reloj en cero, no en negativo" $
      -- El feed no calla al acabar la sesión (2026-09-13 (b)), así que este caso no
      -- es raro: es lo que devuelve al día siguiente.
      fmap (sessionClock dayAfterRace) (trySession feedSessionRace)
        `shouldBe` Right (Just (SessionClock 0 True))

    it "sin restante no hay reloj, aunque venga el instante" $
      fmap (sessionClock raceServedAt) (trySession feedSessionUtcOnly)
        `shouldBe` Right Nothing

  describe "sessionIsLive" $ do
    it "solo una sesión finalizada deja de dar directo" $
      -- `Finalised` es el único estado que sale exactamente una vez en las dos
      -- grabaciones (2026-09-13 (c)); «terminada» cicla por segmento y no sirve.
      map sessionIsLive [SessionInactive, SessionStarted, SessionFinalised]
        `shouldBe` [True, True, False]

    it "un estado que no se reconoce sigue dando directo" $
      -- La ausencia de la señal no es la señal contraria: un estado nuevo del feed
      -- tratado como «acabada» escondería la única fuente que publica en carrera.
      sessionIsLive (SessionUnknown "Aborted") `shouldBe` True

    it "y sobre las dos grabaciones reales, la carrera sí y la clasificación no" $
      -- Contra los fixtures y no contra constructores escritos a mano: lo que se
      -- afirma es que el estado REAL del feed atraviesa el decode y el mapeo hasta
      -- aquí con el sentido correcto.
      --
      -- El `Just` que queda a la vista es la otra mitad de la afirmación: por el
      -- feed el estado llega siempre, así que su ausencia no se prueba aquí — se
      -- prueba donde nace, que es la fuente que no lo publica.
      map
        (fmap (fmap (sessionIsLive . srState) . siState . feedSession raceServedAt) . trySession)
        [feedSessionRace, feedSessionQualy]
        `shouldBe` [Right (Just True), Right (Just False)]

  describe "sessionRolling" $
    it "sigue en pista en marcha, con bandera roja o a cuadros y en un estado nuevo; no antes ni finalizada" $
      map sessionRolling
          [ Just SessionStarted
          , Just SessionRedFlag
          , Just SessionChequered
          , Just (SessionUnknown "Aborted")
          , Just SessionInactive
          , Just SessionFinalised
          , Nothing
          ]
        `shouldBe` [True, True, True, True, False, False, False]

  describe "sessionInProgress" $ do
    it "solo consta que hay carrera con la sesión en marcha o en un estado nuevo" $
      -- La tabla entera de una vez. Son cinco valores para seis situaciones: el
      -- estado ausente y la sesión ausente llegan por el mismo `Nothing`, que es
      -- justo lo que el aplanado hace inalcanzable por separado.
      map sessionInProgress
          [ Just SessionStarted
          , Just (SessionUnknown "Aborted")
          , Just SessionInactive
          , Just SessionFinalised
          , Nothing
          ]
        `shouldBe` [True, True, False, False, False]

    it "y sobre la grabación real, la sesión que rodaba enciende y la acabada no" $
      -- Contra los fixtures, por lo mismo que el caso equivalente de
      -- `sessionIsLive`: lo que se afirma es que el estado REAL atraviesa el decode
      -- y el mapeo con el sentido correcto.
      map
        (fmap (sessionInProgress . fmap srState . siState . feedSession raceServedAt) . trySession)
        [feedSessionRace, feedSessionQualy]
        `shouldBe` [Right True, Right False]

  -- La decisión entera de la escalera sobre el feed, sin levantar red. Vive en el
  -- `Helper` para que estas tres ramas existan: el `Context` solo despacha sobre
  -- ellas, y ahí no habría forma de probarlas.
  describe "feedVerdict" $ do
    it "con filas y la sesión en marcha, sirve el feed" $
      fmap (feedVerdict raceServedAt) (tryLive feedLiveFull)
        `shouldBe` Right (FeedServes (LiveTable (Just raceSessionFixture) feedRowsFixture [] NextUnknown Nothing))

    it "con filas pero la sesión finalizada, NO sirve el feed" $
      -- El feed sigue devolviendo la clasificación final durante horas, y servirla
      -- como `fresh` es afirmar que es de ahora.
      let finalisedParts (FeedFinalised r t) = Just (r, liveRows t)
          finalisedParts _                   = Nothing
       in fmap (finalisedParts . feedVerdict raceServedAt) (tryLive feedLiveFinalised)
            `shouldBe` Right (Just (finalisedHeard', feedRowsFixture))

    it "sin filas no hay tabla, anuncie lo que anuncie la sesión" $
      -- Se mira antes que el estado: la sesión que venga al lado no cambia que no
      -- haya nada que servir.
      fmap (feedVerdict raceServedAt) (tryLive feedLiveEmpty)
        `shouldBe` Right FeedEmpty

    it "con filas y sin sesión, se sirve: la ausencia no es la señal contraria" $
      fmap (feedVerdict raceServedAt) (tryLive feedLiveWithoutSession)
        `shouldBe` Right (FeedServes (LiveTable Nothing feedRowsFixture [] NextUnknown Nothing))

    it "sirve los stints de la misma foto que las filas" $
      fmap (feedVerdict raceServedAt) (tryLive feedLiveWithStints)
        `shouldBe` Right (FeedServes (LiveTable (Just raceSessionFixture) feedRowsFixture [borStint] NextUnknown Nothing))

  -- La tabla que sirve @\/api\/live@ y lee la página. Una respuesta sin @liveStints@ (la
  -- grabación del navegador, o un backend anterior a los stints) se lee sin stints, no
  -- como un fallo que mande la tabla al respaldo.
  describe "LiveTable en el cable" $ do
    it "lo que se codifica se lee igual, stints incluidos" $
      eitherDecode (encode liveTableFixture {liveStints = [borStint]})
        `shouldBe` Right liveTableFixture {liveStints = [borStint]}

    it "sin la clave liveStints se lee con la lista vacía" $
      case toJSON liveTableFixture {liveStints = [borStint]} of
        Object o -> parseEither parseJSON (Object (KM.delete "liveStints" o))
                      `shouldBe` Right liveTableFixture
        other    -> expectationFailure ("no es un objeto: " <> show other)

    it "sin la clave liveEndedAgo se lee Nothing" $
      case toJSON liveTableFixture {liveEndedAgo = Just 12} of
        Object o -> parseEither parseJSON (Object (KM.delete "liveEndedAgo" o))
                      `shouldBe` Right liveTableFixture
        other    -> expectationFailure ("no es un objeto: " <> show other)

    it "liveEndedAgo viaja de ida y vuelta" $
      eitherDecode (encode liveTableFixture {liveEndedAgo = Just 12})
        `shouldBe` Right liveTableFixture {liveEndedAgo = Just 12}

  -- Lo que el log dice cuando un fetch no sale. Hasta el 2026-09-17 no decía nada, y
  -- el rechazo por ritmo de OpenF1 hubo que deducirlo midiendo la API por fuera.
  describe "fetchFailure" $ do
    it "nombra el 429, porque su número no dice qué hacer" $
      -- No es la red ni el servicio caído: es haber preguntado de más. Es el único
      -- status al que se le pone nombre.
      --
      -- 'fetchInstant' trae fracción de segundo, que es lo que da getCurrentTime;
      -- que el esperado no la lleve es lo que afirma que la marca la tira. Va aquí
      -- y no en un caso propio porque comparar la línea entera ya lo cubre.
      fetchFailure fetchInstant "el nombre de la sesión" (Just 429) "lo que sea"
        `shouldBe`
          "2026-09-11T14:03:22Z [live] el nombre de la sesión: \
          \HTTP 429, límite de peticiones de la fuente"

    it "los demás status van a secas, que para eso son códigos conocidos" $
      fetchFailure fetchInstant "las filas" (Just 503) "lo que sea"
        `shouldBe` "2026-09-11T14:03:22Z [live] las filas: HTTP 503"

    it "sin status sirve el texto de la excepción, que es lo único que distingue" $
      -- Conexión rechazada, techo vencido y un 200 con otra forma no tienen número
      -- que las nombre; su texto sí las separa.
      fetchFailure fetchInstant "el calendario" Nothing
        "ConnectionFailure: connect: does not exist"
        `shouldBe`
          "2026-09-11T14:03:22Z [live] el calendario: \
          \ConnectionFailure: connect: does not exist"

    it "el prefijo y el nombre de lo que se pedía van siempre, haya status o no" $
      -- Es lo que permite filtrar el log por área sin adivinar, y saber cuál de los
      -- tres fetch calló sin leer el código.
      map (T.isInfixOf "[live] el calendario: ")
          [ fetchFailure fetchInstant "el calendario" (Just 429) "x"
          , fetchFailure fetchInstant "el calendario" Nothing "x"
          ]
        `shouldBe` [True, True]

    it "la marca del log y la de la cabecera salen de la misma forma" $
      -- Si divergieran, cruzar los dos instrumentos exigiría convertir, y una
      -- conversión a mano es justo donde se cuela el error que no se ve releyendo.
      T.isPrefixOf (isoInstant fetchInstant)
        (fetchFailure fetchInstant "las filas" (Just 503) "x")
        `shouldBe` True

  describe "clockVerdict" $ do
    it "en frío no baja: nadie ha preguntado nunca" $
      -- Es el estado con el que arranca el proceso, y es lo que hace que un backend
      -- levantado y sin mirar cueste cero, como hoy.
      clockVerdict raceStartsAt False Nothing `shouldBe` ClockIdle

    it "con lector reciente y sin sesión, baja" $
      clockVerdict (addUTCTime 10 raceStartsAt) False (Just raceStartsAt)
        `shouldBe` ClockAsks

    it "con sesión y la página preguntando, el reloj se salta la foto: ya la pidió ella" $
      -- La página pregunta cada 10 s y el periodo son 20: con ella abierta, el reloj
      -- no añade ninguna foto.
      clockVerdict (addUTCTime 1 raceStartsAt) True (Just raceStartsAt)
        `shouldBe` ClockFeedAsked

    it "con sesión y nadie mirando, el reloj pide la foto: el reposo no manda ahí" $
      -- Es el caso por el que existe: lo que pasa en pista antes de abrir la página
      -- (los sectores de la mejor vuelta) solo se guarda si alguien pide la foto.
      clockVerdict (addUTCTime 3600 raceStartsAt) True (Just raceStartsAt)
        `shouldBe` ClockFeedPhoto

    it "con sesión y el proceso recién arrancado, también pide la foto" $
      clockVerdict raceStartsAt True Nothing `shouldBe` ClockFeedPhoto

    it "el borde del periodo de la foto: a los 19,9 s ya la pidió la página; a los 20, no" $
      map (\s -> clockVerdict (addUTCTime s raceStartsAt) True (Just raceStartsAt))
          [0, 19.9, 20, 39.9, 40]
        `shouldBe` [ ClockFeedAsked, ClockFeedAsked, ClockFeedPhoto, ClockFeedPhoto
                   , ClockFeedPhoto ]

    it "con sesión, un instante del futuro no cuenta como foto pedida: se pide" $
      -- Solo sale de un reloj del sistema que ha retrocedido; darlo por pedida
      -- dejaría sin foto todo lo que retrocedió, sin nadie mirando.
      clockVerdict raceStartsAt True (Just (addUTCTime 300 raceStartsAt))
        `shouldBe` ClockFeedPhoto

    it "el borde del reposo: justo antes baja, justo en el umbral ya no" $
      -- Dos periodos son 40 s. A los 39,9 todavía hay lector; a los 40 exactos, no.
      map (\s -> clockVerdict (addUTCTime s raceStartsAt) False (Just raceStartsAt))
          [0, 20, 39.9, 40, 60]
        `shouldBe` [ClockAsks, ClockAsks, ClockAsks, ClockIdle, ClockIdle]

    it "un instante del futuro cuenta como lector, no como reposo" $
      -- Solo sale de un reloj del sistema que ha retrocedido. Darlo por viejo
      -- pararía el reloj con la página abierta delante, que es el fallo caro.
      clockVerdict raceStartsAt False (Just (addUTCTime 300 raceStartsAt))
        `shouldBe` ClockAsks

    it "el umbral de reposo son dos periodos, y sale del periodo" $
      -- Si alguien cambia el periodo, el umbral tiene que moverse con él: son el
      -- mismo número dicho dos veces, no dos números que mantener sincronizados.
      openf1ClockIdle `shouldBe` 2 * openf1ClockPeriod

    prop "con la ventana del feed abierta nunca baja ni reposa, mire quien mire"
      neverAsksInsideFeedWindow

    prop "con la ventana abierta, la foto se salta solo si la página preguntó en el periodo"
      skipsPhotoOnlyWhenAskedThisPeriod

    it "el periodo de la foto es el del reloj" $
      -- La propiedad de arriba escribe 20 a mano; si el periodo cambia, esto avisa
      -- antes de que la propiedad pase a comprobar otra cosa.
      openf1ClockPeriod `shouldBe` 20

  describe "servedFromBox" $ do
    it "el borde del umbral: hasta los 40 s es reciente, desde ahí ya no" $
      -- Los 40 s solo se alcanzan con el reloj parado por reposo, muerto, o bajando
      -- contra un rechazo. Los tres son «no se ha vuelto a saber», y ése es el sello
      -- que la página ya sabe enseñar.
      map (fst . servedFromBox' raceStartsAt) [0, 20, 39.9, 40, 600]
        `shouldBe` [Recent, Recent, Recent, Cached, Cached]

    it "un instante del futuro cae en cached, no en reciente" $
      -- Solo sale de un reloj del sistema que ha retrocedido, y ahí no se puede
      -- afirmar que el dato sea de ahora.
      fst (servedFromBox' raceStartsAt (-300)) `shouldBe` Cached

    it "nunca devuelve fresh, porque aquí nadie ha salido a la red" $
      -- 'Fresh' afirma una bajada hecha en esta misma petición. Servir desde la caja
      -- no lo es, por reciente que sea. Se siembran las dos ramas a propósito: con
      -- solo las recientes, la aserción pasaría con la rama vieja rota.
      map (fst . servedFromBox' raceStartsAt) [0, 5, 19, 41, 3600]
        `shouldNotContain` [Fresh]

    it "el sello y el reloj de la sesión salen acordes, y por eso salen juntos" $
      -- Es lo que justifica devolver los dos de una sola función: separarlos dejaría
      -- escribir la combinación imposible, un sello que dice «de ahora» sobre un
      -- reloj parado. A los 12 s el restante baja de 5400 a 5388 y el reloj sigue
      -- andando; a los 41 se para y el número se queda donde estaba, diciendo cuánto
      -- quedaba cuando se supo.
      map (boxClock . servedFromBox' raceStartsAt) [12, 41]
        `shouldBe`
          [ (Recent, Just (SessionClock 5388 True))
          , (Cached, Just (SessionClock 5400 False))
          ]

  describe "freezeClock" $ do
    it "para el reloj sin borrarlo ni tocar nada más de la sesión" $
      -- El número guardado sigue diciendo cuánto quedaba al tomarse el dato, y el
      -- instante de esa toma viaja en cabecera propia. Lo que deja de ser cierto
      -- es que siga descontando.
      freezeClock raceSessionFixture
        `shouldBe` raceSessionFixture { siClock = Just (SessionClock 5400 False) }

    it "una sesión sin reloj sigue sin él, y no se inventa uno parado" $
      -- Cuatro de las cinco sesiones de un fin de semana llegan sin reloj en la
      -- foto; «parado en cero» diría que la sesión acabó.
      freezeClock (raceSessionFixture { siClock = Nothing })
        `shouldBe` raceSessionFixture { siClock = Nothing }

    it "un reloj ya parado no cambia, así que congelar dos veces es congelar una" $
      -- Es lo que pasa al servir desde la cache algo que ya salió de ella.
      (freezeClock . freezeClock) raceSessionFixture
        `shouldBe` freezeClock raceSessionFixture

  -- La otra punta del 59: entre el «finalizada» del feed y la vuelta de OpenF1 se sirve
  -- lo guardado, que era la última tabla del feed con «en marcha».
  describe "finaliseBox" $ do
    it "lo guardado del feed pasa a finalizada de oídas, con su instante y sus filas" $
      -- El instante no se mueve: lo servido sigue diciendo de cuándo es la tabla.
      finaliseBox finalisedHeard' (raceStartsAt, Feed, liveTableFixture)
        `shouldBe`
          ( raceStartsAt
          , Feed
          , liveTableFixture
              { liveSession = Just raceSessionFixture { siState = Just finalisedHeard' } }
          )

    it "lo que salió de OpenF1 no se toca, porque el feed no habla de esa tabla" $
      finaliseBox finalisedHeard' (raceStartsAt, OpenF1, liveTableFixture)
        `shouldBe` (raceStartsAt, OpenF1, liveTableFixture)

    it "sin sesión no hay a quién ponérselo, y la tabla sigue igual" $
      let bare = liveTableFixture { liveSession = Nothing }
       in finaliseBox finalisedHeard' (raceStartsAt, Feed, bare) `shouldBe` (raceStartsAt, Feed, bare)

    it "una finalizada deducida tras la bandera sigue deducida, y lleva su asterisco" $
      let derived = StateReading SessionFinalised Derived
       in finaliseBox derived (raceStartsAt, Feed, liveTableFixture)
            `shouldBe`
              ( raceStartsAt
              , Feed
              , liveTableFixture
                  { liveSession = Just raceSessionFixture { siState = Just derived } }
              )

  -- Entre sesiones: la tabla del feed mientras la dé y, cuando se vacía, la de FastF1
  -- (2026-12-11 (n)); la foto cada 5 min mientras lo guardado sea del feed, y ninguna
  -- tras el relevo (2026-12-14 (c), O-P2 b).
  describe "handover" $ do
    let raceAt   = floor (utcTimeToPOSIXSeconds raceStartsAt) :: Int
        season   =
          [ SeasonRace 18 "Spanish Grand Prix"
              [ SeasonSession (SessionKey 2026 18 Qualifying) (raceAt - 86400)
              , SeasonSession (SessionKey 2026 18 Race) raceAt ] ]
        raceKey  = SessionKey 2026 18 Race
        after h  = addUTCTime (h * 3600) raceStartsAt
        finalised = liveTableFixture { liveSession = Just raceSessionFixture { siState = Just finalisedHeard' } }
        rowsPhoto = FeedFinalised finalisedHeard' liveTableFixture
        fastTable = liveTableFixture { liveStints = [borStint] }
    it "feed con filas, filas, vacío, FastF1 sin la sesión y FastF1 entera" $
      let box2 = Just (after 3, Feed, finalised)
          box4 = Just (after 30, FastF1, fastTable)
       in [ handover (after 2) season Nothing rowsPhoto
          , handover (after 3) season (Just (after 2, Feed, finalised)) rowsPhoto
          , handover (after 29) season box2 FeedEmpty
          , handover (after 30) season box2 FeedEmpty
          , handover (after 31) season box4 FeedEmpty
          , handover (after 32) season box4 rowsPhoto
          ]
            `shouldBe`
              [ HandoverStore (after 2, Feed, finalised)
              , HandoverStore (after 3, Feed, finalised)
              , HandoverFastF1 raceKey
              , HandoverFastF1 raceKey
              , HandoverNothing
              , HandoverNothing
              ]

    it "al arrancar sin nada guardado y con el feed vacío, la última sesión empezada del calendario" $
      [ handover (after 30) season Nothing FeedEmpty
      , handover (addUTCTime (-3600) raceStartsAt) season Nothing FeedEmpty
      ]
        `shouldBe` [HandoverFastF1 raceKey, HandoverFastF1 (SessionKey 2026 18 Qualifying)]

    it "sin calendario o sin ninguna sesión empezada, nada" $
      [ handover (after 30) [] Nothing FeedEmpty
      , handover (addUTCTime (-2 * 86400) raceStartsAt) season Nothing FeedEmpty
      ]
        `shouldBe` [HandoverNothing, HandoverNothing]

    it "lo guardado del feed que no casa con el calendario no se releva" $
      let qualyBox = Just (after 3, Feed, liveTableFixture { liveSession = Just raceSessionFixture { siName = "Qualifying" } })
          bareBox  = Just (after 3, Feed, liveTableFixture { liveSession = Nothing })
       in [handover (after 30) season qualyBox FeedEmpty, handover (after 30) season bareBox FeedEmpty]
            `shouldBe` [HandoverNothing, HandoverNothing]

    it "lo que el feed aún da por en marcha se guarda tal cual" $
      handover (after 2) season Nothing (FeedServes liveTableFixture)
        `shouldBe` HandoverStore (after 2, Feed, liveTableFixture)

    it "la foto: sin ninguna, ya; luego cada 5 min mientras lo guardado sea del feed" $
      let photo = after 2
       in [ handoverPhotoDue photo Nothing (Just Feed)
          , handoverPhotoDue photo Nothing Nothing
          , handoverPhotoDue (addUTCTime 299 photo) (Just photo) (Just Feed)
          , handoverPhotoDue (addUTCTime handoverPhotoPeriod photo) (Just photo) (Just Feed)
          , handoverPhotoDue (addUTCTime handoverPhotoPeriod photo) (Just photo) Nothing
          ]
            `shouldBe` [True, True, False, True, True]

    it "la foto: ninguna tras el relevo, pase lo que pase" $
      [ handoverPhotoDue (after 40) Nothing (Just FastF1)
      , handoverPhotoDue (after 40) (Just (after 30)) (Just FastF1)
      ]
        `shouldBe` [False, False]

    it "la foto: una última del futuro (el reloj retrocedió) cuenta como vieja" $
      handoverPhotoDue (after 2) (Just (after 3)) (Just Feed) `shouldBe` True

  -- La bandera a cuadros, con los avisos REALES de control de carrera de la
  -- clasificación de Malasia (2026-10-03): la foto de las 07:50 aún traía la bandera
  -- de la P3, y la sesión empezaba a las 16:00 locales, 08:00 UTC.
  describe "feedSession con la bandera a cuadros" $ do
    let stateAt upTo field now =
          siState (feedSession now (malaysiaQuali upTo field))

    it "antes de empezar, la bandera de la sesión anterior no cuenta" $
      -- El estado del campo manda igual (Inactive), pero se comprueba también con
      -- «en marcha» para que la aserción no pase solo porque el campo no lo sea.
      map (\field -> stateAt "2026-10-03T07:50:00" field (malaysiaAt 7 50 0))
          ["Inactive", "Started"]
        `shouldBe`
          [ Just (StateReading SessionInactive Heard)
          , Just (StateReading SessionStarted Heard)
          ]

    it "tras la bandera de Q1, bandera a cuadros; con la verde de Q2, en marcha" $
      [ stateAt "2026-10-03T08:18:30" "Started" (malaysiaAt 8 18 30)
      , stateAt "2026-10-03T08:26:00" "Started" (malaysiaAt 8 26 0)
      ]
        `shouldBe`
          [ Just (StateReading SessionChequered Heard)
          , Just (StateReading SessionStarted Heard)
          ]

    it "sin otra salida en 12 min, finalizada y deducida; un segundo antes, todavía no" $
      -- La bandera de Q3 cayó a las 09:00:00. En la grabación el feed dijo
      -- «Finalised» a las 09:04:01, así que esto solo salta si no lo dice.
      map (stateAt "2026-10-03T09:01:00" "Started" . (\(h, m, s) -> malaysiaAt h m s))
          [(9, 1, 0), (9, 11, 59), (9, 12, 0)]
        `shouldBe`
          [ Just (StateReading SessionChequered Heard)
          , Just (StateReading SessionChequered Heard)
          , Just (StateReading SessionFinalised Derived)
          ]

    it "el 12 min está por encima de los descansos y del tramo hasta el Finalised" $
      -- 7:00 en los seis descansos medidos; 10:30 el tramo más largo medido entre
      -- la bandera y el «Finalised» (P2 de Bakú).
      (chequeredGrace > 7 * 60, chequeredGrace > 10 * 60 + 30) `shouldBe` (True, True)

    it "si el campo ya dice finalizada, gana el campo" $
      stateAt "2026-10-03T09:04:01" "Finalised" (malaysiaAt 9 4 1)
        `shouldBe` Just (StateReading SessionFinalised Heard)

    it "sin hora de inicio no cuenta ningún aviso" $
      let fs = (malaysiaQuali "2026-10-03T08:18:30" "Started") { fsStartDate = Nothing }
       in siState (feedSession (malaysiaAt 8 18 30) fs)
            `shouldBe` Just (StateReading SessionStarted Heard)

    it "una bandera de sector no es la de la pista" $
      let fs = (malaysiaQuali "2026-10-03T08:00:00" "Started")
                 { fsFlags = [FeedFlag "2026-10-03T08:10:00" "CHEQUERED" "Sector"] }
       in siState (feedSession (malaysiaAt 8 11 0) fs)
            `shouldBe` Just (StateReading SessionStarted Heard)

    it "un desfase negativo también se resta: 09:00 a −4 h es 13:00 UTC" $
      let fs flagAt = (malaysiaQuali "" "Started")
                        { fsStartDate = Just "2026-10-03T09:00:00"
                        , fsGmtOffset = Just "-04:00:00"
                        , fsFlags     = [FeedFlag flagAt "CHEQUERED" "Track"]
                        }
       in map (\flagAt -> siState (feedSession (malaysiaAt 13 31 0) (fs flagAt)))
              ["2026-10-03T12:59:00", "2026-10-03T13:30:00"]
            `shouldBe`
              [ Just (StateReading SessionStarted Heard)
              , Just (StateReading SessionChequered Heard)
              ]

    -- La bandera de una parte que no es la última deja el reloj parado; la última
    -- cuenta ya a la siguiente, sin esperar al «Finalised» (4–10½ min después).
    let chequered s = Just s {siState = Just (StateReading SessionChequered Heard)}
        quali part entries =
          raceSessionFixture {siType = "Qualifying", siPart = part, siEntries = entries}
        bahrain =
          [ScheduledSession "Race" 1308 "Bahrain Grand Prix" (malaysiaAt 31 0 0) (malaysiaAt 33 0 0)]
        next = NextAfter "Bahrain Grand Prix" (22 * 3600 - 60)

    it "con la bandera a cuadros de Q1 o Q2 la derecha de la banda calla, como rodando" $
      map (\p -> upNext (malaysiaAt 9 1 0) (chequered (quali (Just p) [22, 16, 10])) bahrain) [1, 2]
        `shouldBe` [NextSilent, NextSilent]

    it "con la ÚLTIMA bandera a cuadros cuenta ya a la siguiente" $
      -- Una carrera, una práctica, la Q3 con sus partes y la tercera sin ellas.
      map (\s -> upNext (malaysiaAt 9 1 0) (chequered s) bahrain)
          [ raceSessionFixture
          , raceSessionFixture {siType = "Practice", siName = "Practice 3", siLaps = Nothing}
          , quali (Just 3) [22, 16, 10]
          , quali (Just 3) []
          ]
        `shouldBe` replicate 4 next

    it "una clasificación sin parte conocida no tiene su bandera por última" $
      upNext (malaysiaAt 9 1 0) (chequered (quali Nothing [])) bahrain
        `shouldBe` NextSilent

    it "y con la sesión en marcha, la misma carrera sigue callando" $
      -- El control: lo que cuenta a la siguiente es la bandera, no el tipo de sesión.
      upNext (malaysiaAt 9 1 0) (Just raceSessionFixture) bahrain `shouldBe` NextSilent

  -- El descanso alargado, con los avisos REALES de la clasificación Sprint de Singapur
  -- (2026-10-09, 20:30 locales, 12:30 UTC): la bandera de SQ1 a las 12:52:09, «START
  -- OF SQ2 WILL BE DELAYED» a las 12:55:03, «SQ2 WILL START AT 21:11» a las 13:05:26
  -- y la verde de SQ2 a las 13:11:00, 19 min después de la bandera.
  describe "feedSession con la parte siguiente anunciada" $ do
    let at :: Int -> Int -> Int -> UTCTime
        at h m s = addUTCTime (fromIntegral (h * 3600 + m * 60 + s))
                     (UTCTime (fromGregorian 2026 10 9) 0)
        notice u msg = FeedNotice u "Other" msg
        sq = (malaysiaQuali "" "Started")
               { fsName      = "Sprint Qualifying"
               , fsStartDate = Just "2026-10-09T20:30:00"
               , fsFlags     =
                   [ FeedFlag "2026-10-09T12:30:00" "GREEN"     "Track"
                   , FeedFlag "2026-10-09T12:35:52" "RED"       "Track"
                   , FeedFlag "2026-10-09T12:38:22" "CLEAR"     "Track"
                   , FeedFlag "2026-10-09T12:46:00" "GREEN"     "Track"
                   , FeedFlag "2026-10-09T12:52:09" "CHEQUERED" "Track"
                   , FeedFlag "2026-10-09T13:11:00" "GREEN"     "Track"
                   , FeedFlag "2026-10-09T13:21:00" "CHEQUERED" "Track"
                   , FeedFlag "2026-10-09T13:28:00" "GREEN"     "Track"
                   , FeedFlag "2026-10-09T13:36:00" "CHEQUERED" "Track"
                   ]
               , fsNotices   =
                   [ notice "2026-10-09T12:55:03" "START OF SQ2 WILL BE DELAYED"
                   , notice "2026-10-09T13:05:26" "SQ2 WILL START AT 21:11"
                   , notice "2026-10-09T13:25:01" "SQ3 WILL START AT 21:28"
                   ]
               }
        -- Lo que había llegado hasta `upTo`, servido en ese instante.
        upTo u fs = fs { fsFlags   = filter ((<= u) . ffUtc) (fsFlags fs)
                       , fsNotices = filter ((<= u) . fnUtc) (fsNotices fs) }
        stateAt fs (u, (h, m, s)) = siState (feedSession (at h m s) (upTo u fs))

    it "con el retraso de SQ2 anunciado, pasados los 12 min sigue la bandera, y con la verde, en marcha" $
      map (stateAt sq)
          [ ("2026-10-09T13:05:00", (13, 5, 0))
          , ("2026-10-09T13:10:59", (13, 10, 59))
          , ("2026-10-09T13:11:30", (13, 11, 30))
          ]
        `shouldBe`
          [ Just (StateReading SessionChequered Heard)
          , Just (StateReading SessionChequered Heard)
          , Just (StateReading SessionStarted Heard)
          ]

    it "la hora anunciada de la parte cuenta igual que el retraso" $
      let onlyTime = sq { fsNotices = filter ((/= "START OF SQ2 WILL BE DELAYED") . fnMessage) (fsNotices sq) }
       in stateAt onlyTime ("2026-10-09T13:06:00", (13, 6, 0))
            `shouldBe` Just (StateReading SessionChequered Heard)

    it "un retraso que no nombra parte no cuenta, y a los 12 min queda deducida" $
      let unnamed = sq { fsNotices = [notice "2026-10-09T12:55:03" "DELAYED START"] }
       in stateAt unnamed ("2026-10-09T13:05:00", (13, 5, 0))
            `shouldBe` Just (StateReading SessionFinalised Derived)

    it "un aviso anterior a la bandera no cuenta" $
      let early = sq { fsNotices = [notice "2026-10-09T12:50:00" "START OF SQ2 WILL BE DELAYED"] }
       in stateAt early ("2026-10-09T13:05:00", (13, 5, 0))
            `shouldBe` Just (StateReading SessionFinalised Derived)

    it "fuera de una clasificación el aviso no cuenta" $
      stateAt sq { fsType = "Practice" } ("2026-10-09T13:05:00", (13, 5, 0))
        `shouldBe` Just (StateReading SessionFinalised Derived)

    it "tras la última bandera, sin avisos, a los 12 min queda deducida como siempre" $
      map (stateAt sq)
          [ ("2026-10-09T13:47:59", (13, 47, 59))
          , ("2026-10-09T13:48:00", (13, 48, 0))
          ]
        `shouldBe`
          [ Just (StateReading SessionChequered Heard)
          , Just (StateReading SessionFinalised Derived)
          ]

  -- La roja, con los avisos REALES de control de carrera de la P3 de Malasia
  -- (2026-10-03, 12:30 locales, 04:30 UTC): «RED FLAG» a las 04:54:23, «TRACK
  -- CLEAR» a las 04:56:59 y la verde a las 04:59:00.
  describe "feedSession con bandera roja" $ do
    let p3 = (malaysiaQuali "" "Started")
               { fsName      = "Practice 3"
               , fsStartDate = Just "2026-10-03T12:30:00"
               , fsFlags     =
                   [ FeedFlag "2026-10-03T04:54:23" "RED"   "Track"
                   , FeedFlag "2026-10-03T04:56:59" "CLEAR" "Track"
                   , FeedFlag "2026-10-03T04:59:00" "GREEN" "Track"
                   ]
               }
        -- Los avisos que habían llegado hasta `upTo`, servidos en ese instante.
        stateAt (upTo, (h, m, s)) =
          siState (feedSession (malaysiaAt h m s) p3 { fsFlags = filter ((<= upTo) . ffUtc) (fsFlags p3) })

    it "de la roja a la verde dice «Bandera roja», también tras «TRACK CLEAR»" $
      map stateAt
          [ ("2026-10-03T04:54:30", (4, 54, 30))
          , ("2026-10-03T04:57:30", (4, 57, 30))
          , ("2026-10-03T04:59:30", (4, 59, 30))
          ]
        `shouldBe`
          [ Just (StateReading SessionRedFlag Heard)
          , Just (StateReading SessionRedFlag Heard)
          , Just (StateReading SessionStarted Heard)
          ]

    it "con la roja la derecha de la banda calla, y el punto no dice «en curso»" $ do
      upNext (malaysiaAt 4 55 0)
          (Just raceSessionFixture { siState = Just (StateReading SessionRedFlag Heard) })
          [ScheduledSession "Qualifying" 1308 "Bahrain Grand Prix" (malaysiaAt 8 0 0) (malaysiaAt 9 0 0)]
        `shouldBe` NextSilent
      sessionInProgress (Just SessionRedFlag) `shouldBe` False

    it "la roja viaja como «Red» y vuelve igual" $
      (sessionStateLabel SessionRedFlag, sessionStateFrom "Red")
        `shouldBe` ("Red", SessionRedFlag)

  -- La roja del topic SessionStatus, con los avisos REALES de dos grabaciones: la
  -- carrera de México (2026-11-01, 14:00 locales, 20:00 UTC), cuya roja llegó como
  -- «RED FLAG - RACE SUSPENDED» sin bandera de pista y se reanudó sin verde (topic
  -- `Aborted` 21:06:02, `Started` 21:45:00), y la P1 de Brasil (2026-11-06, 12:30
  -- locales, 15:30 UTC), con la roja también en la pista y el topic en `Inactive`
  -- de 15:47:47 a 15:49:00.
  describe "la roja del topic SessionStatus" $ do
    let instant :: Integer -> Int -> Int -> Int -> UTCTime
        instant d h m s = addUTCTime (fromIntegral (h * 3600 + m * 60 + s))
                            (UTCTime (fromGregorian 2026 11 (fromIntegral d)) 0)
        notice u msg = FeedNotice u "Other" msg
        upTo u fs = fs { fsFlags   = filter ((<= u) . ffUtc) (fsFlags fs)
                       , fsNotices = filter ((<= u) . fnUtc) (fsNotices fs) }
        mexico = (malaysiaQuali "" "Started")
                   { fsType = "Race", fsName = "Race"
                   , fsStartDate = Just "2026-11-01T14:00:00", fsGmtOffset = Just "-06:00:00"
                   , fsFlags =
                       [ FeedFlag "2026-11-01T20:14:53" "CLEAR" "Track"
                       , FeedFlag "2026-11-01T21:08:04" "CLEAR" "Track"
                       ]
                   , fsNotices =
                       [ notice "2026-11-01T21:06:02" "RED FLAG - RACE SUSPENDED"
                       , notice "2026-11-01T21:32:43" "RACE WILL RESUME AT 15:45"
                       ]
                   }
        brazil = (malaysiaQuali "" "Started")
                   { fsType = "Practice", fsName = "Practice 1"
                   , fsStartDate = Just "2026-11-06T12:30:00", fsGmtOffset = Just "-03:00:00"
                   , fsFlags =
                       [ FeedFlag "2026-11-06T15:42:08" "RED"   "Track"
                       , FeedFlag "2026-11-06T15:44:15" "CLEAR" "Track"
                       , FeedFlag "2026-11-06T15:49:00" "GREEN" "Track"
                       ]
                   , fsNotices = [notice "2026-11-06T15:47:44" "SESSION WILL RESUME AT 12:49"]
                   }
        -- Lo que había llegado hasta `u`, con el topic `topic`, servido en `now`.
        servedAt fs topic u now = feedSession now (upTo u fs) { fsTopicStatus = topic }

    it "México: con el topic en Aborted dice «Bandera roja» aunque la pista no lo diga" $
      map (\(topic, u, now) -> siState (servedAt mexico topic u now))
          [ (Just "Started", "2026-11-01T21:05:00", instant 1 21 5 0)
          , (Just "Aborted", "2026-11-01T21:07:00", instant 1 21 7 0)
          , (Just "Aborted", "2026-11-01T21:40:00", instant 1 21 40 0)
          , (Just "Started", "2026-11-01T21:46:00", instant 1 21 46 0)
          ]
        `shouldBe`
          [ Just (StateReading SessionStarted Heard)
          , Just (StateReading SessionRedFlag Heard)
          , Just (StateReading SessionRedFlag Heard)
          , Just (StateReading SessionStarted Heard)
          ]

    it "México: con la roja del topic cuenta hasta «RACE WILL RESUME AT 15:45»" $
      siCountdown (servedAt mexico (Just "Aborted") "2026-11-01T21:35:00" (instant 1 21 35 0))
        `shouldBe` Just (Countdown "Reanuda" 600)

    it "Brasil: con el topic en Inactive y la pista en roja sigue la roja, y la verde la cierra" $
      map (\(u, now) -> (siState (servedAt brazil (Just "Inactive") u now), siCountdown (servedAt brazil (Just "Inactive") u now)))
          [ ("2026-11-06T15:48:00", instant 6 15 48 0)
          , ("2026-11-06T15:49:30", instant 6 15 49 30)
          ]
        `shouldBe`
          [ (Just (StateReading SessionRedFlag Heard), Just (Countdown "Reanuda" 60))
          , (Just (StateReading SessionStarted Heard), Nothing)
          ]

    it "con el topic en Started y la pista en roja, sigue la roja" $
      siState (servedAt brazil (Just "Started") "2026-11-06T15:43:00" (instant 6 15 43 0))
        `shouldBe` Just (StateReading SessionRedFlag Heard)

    it "salvo Aborted, ningún valor del topic cambia lo que dice la pista" $
      let instants = [ ("2026-11-06T15:35:00", instant 6 15 35 0), ("2026-11-06T15:43:00", instant 6 15 43 0)
                     , ("2026-11-06T15:48:00", instant 6 15 48 0), ("2026-11-06T15:50:00", instant 6 15 50 0) ]
          reading topic = [ siState (servedAt brazil topic u now) | (u, now) <- instants ]
       in map reading [Just "Inactive", Just "Started", Just "Finished", Just "Finalised", Just "Ends", Just ""]
            `shouldBe` replicate 6 (reading Nothing)

  -- Los avisos con hora, con los REALES de las grabaciones: la carrera de Malasia
  -- (2026-10-04, 15:00 locales, 07:00 UTC, salida retrasada por lluvia), la
  -- clasificación de Bakú (2026-09-25, 16:00 locales, 12:00 UTC, que salió a las 16:04)
  -- y la roja de la P3 de Malasia.
  describe "las cuentas de control de carrera" $ do
    let at :: Int -> Int -> Int -> Int -> UTCTime
        at d h m s = addUTCTime (fromIntegral (h * 3600 + m * 60 + s))
                       (UTCTime (fromGregorian 2026 10 d) 0)
        notice u msg = FeedNotice u "Other" msg
        race = (malaysiaQuali "" "Inactive")
                 { fsType = "Race", fsName = "Race", fsFlags = []
                 , fsStartDate = Just "2026-10-04T15:00:00"
                 , fsNotices =
                     [ notice "2026-10-04T06:42:57" "DELAYED START"
                     , notice "2026-10-04T07:30:05" "FORMATION LAP WILL START AT 15:40"
                     , notice "2026-10-04T07:45:11" "STARTING PROCEDURE SUSPENDED"
                     , notice "2026-10-04T08:22:26" "RACE WILL START AT 16:33"
                     ]
                 }
        upTo u fs = fs { fsNotices = filter ((<= u) . fnUtc) (fsNotices fs) }
        startAt u now = siStart (feedSession now (upTo u race))

    it "lee las formas grabadas, con la hora local que anuncian" $
      map parseNotice
          [ "DELAYED START", "START OF QUALIFYING WILL BE DELAYED", "START OF SQ2 WILL BE DELAYED"
          , "FORMATION LAP WILL START AT 15:40", "RACE WILL START AT 16:33"
          , "Q1 WILL START AT 16:04", "SQ3 WILL START AT 16:51"
          , "SESSION WILL RESUME AT 12:59", "TRACK SURFACE SLIPPERY IN TRACK SECTOR 5"
          , "Q2 WILL START AT 16:49", "Q1 WILL RESUME AT 16:26", "Q3 WILL START AT 17:14"
          , "Q2 WILL START AT 20:27", "Q2 WILL NOT BE RESUMED", "START OF Q3 WILL BE DELAYED"
          , "Q2 WILL BE DELAYED"
          ]
        `shouldBe`
          [ Just (NoticeDelay Nothing), Just (NoticeDelay Nothing), Just (NoticeDelay (Just 2))
          , Just (NoticeAt AnnouncedFormation (15, 40)), Just (NoticeAt AnnouncedStart (16, 33))
          , Just (NoticeAt (AnnouncedPart 1) (16, 4)), Just (NoticeAt (AnnouncedPart 3) (16, 51))
          , Just (NoticeAt AnnouncedResume (12, 59)), Nothing
          , Just (NoticeAt (AnnouncedPart 2) (16, 49)), Just (NoticeAt AnnouncedResume (16, 26))
          , Just (NoticeAt (AnnouncedPart 3) (17, 14)), Just (NoticeAt (AnnouncedPart 2) (20, 27))
          , Nothing, Just (NoticeDelay (Just 3)), Just (NoticeDelay (Just 2))
          ]

    it "la hora local anunciada pasa a UTC con el desfase, y cerca de medianoche, al día siguiente" $ do
      announcedAt (8 * 3600) (at 4 8 22 26) (16, 33) `shouldBe` at 4 8 33 0
      announcedAt (8 * 3600) (at 4 15 50 0) (0, 10) `shouldBe` at 4 16 10 0

    it "las pausas grabadas: la hora local anunciada pasa a UTC con el desfase de cada circuito" $ do
      let utc y mo d h mi s = UTCTime (fromGregorian y mo d) (fromIntegral (h * 3600 + mi * 60 + s :: Int))
      shouldBe
        [ announcedAt (-3 * 3600) (utc 2026 11 7 19 45 28) (16, 49)
        , announcedAt (-3 * 3600) (utc 2026 11 7 20 10 42) (17, 14)
        , announcedAt (-3 * 3600) (utc 2026 11 7 19 23 11) (16, 26)
        , announcedAt (-6 * 3600) (utc 2026 10 31 21 29 42) (15, 33)
        , announcedAt (-8 * 3600) (utc 2026 11 21 4 24 11) (20, 27)
        ]
        [ utc 2026 11 7 19 49 0, utc 2026 11 7 20 14 0, utc 2026 11 7 19 26 0
        , utc 2026 10 31 21 33 0, utc 2026 11 21 4 27 0 ]

    it "Malasia: antes de los avisos nada; «DELAYED START» ya es «sale tarde», 18 min antes" $
      [ startAt "2026-10-04T06:40:00" (at 4 6 40 0)
      , startAt "2026-10-04T06:50:00" (at 4 6 50 0)
      ]
        `shouldBe` [Nothing, Just StartDelayed]

    it "Malasia: cuenta hasta la hora anunciada, y al pasarla sin salir, «sale tarde»" $
      [ startAt "2026-10-04T07:30:30" (at 4 7 30 30)
      , startAt "2026-10-04T07:41:00" (at 4 7 41 0)
      , startAt "2026-10-04T08:22:30" (at 4 8 22 30)
      ]
        `shouldBe`
          [ Just (StartAnnounced (Countdown "Vuelta de formación" 570))
          , Just StartDelayed
          , Just (StartAnnounced (Countdown "Salida" 630))
          ]

    it "sin ningún aviso, pasada la hora prevista también sale tarde" $
      startAt "" (at 4 7 0 30) `shouldBe` Just StartDelayed

    it "un aviso de más de 45 min antes de la hora prevista no cuenta" $
      let early = race { fsNotices = [notice "2026-10-04T06:14:00" "DELAYED START"] }
       in siStart (feedSession (at 4 6 50 0) early) `shouldBe` Nothing

    it "con la sesión ya en marcha no se habla de la salida" $
      siStart (feedSession (at 4 8 40 0) race { fsState = "Started" }) `shouldBe` Nothing

    it "la derecha de la banda dice lo que dice la sesión que sale tarde" $
      let shown = feedSession (at 4 8 22 30) (upTo "2026-10-04T08:22:30" race)
          cal   = [ScheduledSession "Practice 1" 1309 "Singapore Grand Prix" (at 9 8 30 0) (at 9 9 30 0)]
       in upNext (at 4 8 22 30) (Just shown) cal `shouldBe` NextAnnounced (Countdown "Salida" 630)

    it "Bakú: la clasificación que sale tarde cuenta hasta Q1; en la Sprint, hasta SQ1" $
      let baku name = (malaysiaQuali "" "Inactive")
                        { fsName = name, fsFlags = []
                        , fsStartDate = Just "2026-09-25T16:00:00"
                        , fsGmtOffset = Just "04:00:00"
                        , fsNotices = [ notice "2026-09-25T11:57:33" "START OF QUALIFYING WILL BE DELAYED"
                                      , notice "2026-09-25T12:00:34" "Q1 WILL START AT 16:04" ]
                        }
          now = addUTCTime (12 * 3600 + 60) (UTCTime (fromGregorian 2026 9 25) 0)
       in map (siStart . feedSession now . baku) ["Qualifying", "Sprint Qualifying"]
            `shouldBe` [ Just (StartAnnounced (Countdown "Q1" 180))
                       , Just (StartAnnounced (Countdown "SQ1" 180)) ]

    it "Bakú: en el descanso tras la bandera cuenta hasta la parte siguiente" $
      let bakuQ = (malaysiaQuali "" "Started")
                    { fsStartDate = Just "2026-09-25T16:00:00"
                    , fsGmtOffset = Just "04:00:00"
                    , fsFlags = [ FeedFlag "2026-09-25T12:04:00" "GREEN" "Track"
                                , FeedFlag "2026-09-25T12:22:00" "CHEQUERED" "Track" ]
                    , fsNotices = [ notice "2026-09-25T12:00:34" "Q1 WILL START AT 16:04"
                                  , notice "2026-09-25T12:27:16" "Q2 WILL START AT 16:29" ]
                    }
          now = addUTCTime (12 * 3600 + 28 * 60) (UTCTime (fromGregorian 2026 9 25) 0)
       in siCountdown (feedSession now bakuQ) `shouldBe` Just (Countdown "Q2" 60)

    it "P3 de Malasia: con la roja cuenta hasta la reanudación, y con la verde se acaba" $
      let p3 flags = (malaysiaQuali "" "Started")
                       { fsStartDate = Just "2026-10-03T12:30:00"
                       , fsFlags = flags
                       , fsNotices = [notice "2026-10-03T04:57:59" "SESSION WILL RESUME AT 12:59"]
                       }
          red   = [FeedFlag "2026-10-03T04:54:23" "RED" "Track"]
          green = red <> [FeedFlag "2026-10-03T04:59:00" "GREEN" "Track"]
       in [ siCountdown (feedSession (at 3 4 58 0) (p3 red))
          , siCountdown (feedSession (at 3 4 59 30) (p3 green))
          ]
            `shouldBe` [Just (Countdown "Reanuda" 60), Nothing]

    it "Brasil Q2: con la roja y la parte que no se reanuda cuenta hasta Q3; sin el aviso de Q3, nada" $
      let q2 = (malaysiaQuali "" "Started")
                 { fsType = "Qualifying", fsName = "Qualifying"
                 , fsStartDate = Just "2026-11-07T15:00:00", fsGmtOffset = Just "-03:00:00"
                 , fsTopicStatus = Just "Finished", fsPart = Just 2
                 , fsFlags = [FeedFlag "2026-11-07T20:03:18" "RED" "Track"]
                 , fsNotices =
                     [ notice "2026-11-07T20:04:28" "Q2 WILL NOT BE RESUMED"
                     , notice "2026-11-07T20:05:01" "START OF Q3 WILL BE DELAYED"
                     , notice "2026-11-07T20:10:42" "Q3 WILL START AT 17:14"
                     ]
                 }
          early = q2 { fsNotices = take 2 (fsNotices q2) }
          shownAt fs h m s = let sh = feedSession (UTCTime (fromGregorian 2026 11 7) (fromIntegral (h * 3600 + m * 60 + s :: Int))) fs
                              in (siState sh, siCountdown sh)
       in [ shownAt q2 20 11 0, shownAt early 20 6 0 ]
            `shouldBe`
              [ (Just (StateReading SessionRedFlag Heard), Just (Countdown "Q3" 180))
              , (Just (StateReading SessionRedFlag Heard), Nothing)
              ]

    it "Brasil Q1: con la roja y «Q1 WILL RESUME AT 16:26» sigue contando hasta la reanudación" $
      let q1 = (malaysiaQuali "" "Started")
                 { fsType = "Qualifying", fsName = "Qualifying"
                 , fsStartDate = Just "2026-11-07T15:00:00", fsGmtOffset = Just "-03:00:00"
                 , fsTopicStatus = Just "Inactive", fsPart = Just 1
                 , fsFlags = [FeedFlag "2026-11-07T18:02:23" "RED" "Track"]
                 , fsNotices = [notice "2026-11-07T19:23:11" "Q1 WILL RESUME AT 16:26"]
                 }
       in siCountdown (feedSession (UTCTime (fromGregorian 2026 11 7) (19 * 3600 + 24 * 60)) q1)
            `shouldBe` Just (Countdown "Reanuda" 120)

    it "de lo guardado no sale ninguna cuenta: la salida anunciada pasa a «sale tarde»" $
      let shown = feedSession (at 4 8 22 30) (upTo "2026-10-04T08:22:30" race)
       in (siCountdown (freezeClock shown), siStart (freezeClock shown))
            `shouldBe` (Nothing, Just StartDelayed)

    it "la cuenta en texto lleva la hora local del final, y da la vuelta a medianoche" $ do
      countdownText (6 * 3600 + 27 * 60 + 16) (Countdown "Q2" 104) `shouldBe` "Q2 en 1:44 · 06:29 (anunciada)"
      countdownText (23 * 3600 + 59 * 60) (Countdown "Salida" 120) `shouldBe` "Salida en 2:00 · 00:01 (anunciada)"
      upNextLabel 0 NextDelayed `shouldBe` "Salida retrasada"
      catchUp 4 (NextAnnounced (Countdown "Salida" 10)) `shouldBe` NextAnnounced (Countdown "Salida" 6)

    it "en el sitio del estado la cuenta va detrás de la bandera, y con la sesión rodando no" $
      [ bandPieces (Just SessionChequered) Nothing (Just "Q2 en 1:44 · 06:29")
      , bandPieces (Just SessionStarted) Nothing (Just "Q2 en 1:44 · 06:29")
      ]
        `shouldBe`
          [ [PieceFlag ChequeredFlag, PieceWord "Q2 en 1:44 · 06:29"]
          , [PieceWord "En marcha"] ]

  describe "trackCondition" $ do
    it "nombra amarilla, Safety Car, roja, VSC y VSC terminando; lo despejado no dice nada" $
      map (trackCondition . (`FeedTrack` "")) ["1", "2", "4", "5", "6", "7", "3", ""]
        `shouldBe`
          [ Nothing, Just TrackYellow, Just TrackSafetyCar, Just TrackRed
          , Just TrackVsc, Just TrackVscEnding, Nothing, Nothing ]

    it "la sesión servida lleva la pista" $
      fmap (siTrack . feedSession raceServedAt)
           (trySession "{\"siTrack\":{\"status\":\"2\",\"message\":\"Yellow\"}}")
        `shouldBe` Right (Just TrackYellow)

    it "la bandera viaja como «Chequered», se lee y se dice «Bandera a cuadros»" $
      ( sessionStateLabel SessionChequered
      , sessionStateFrom "Chequered"
      , sessionStateWord SessionChequered
      , sessionInProgress (Just SessionChequered)
      , sessionIsLive SessionChequered
      )
        `shouldBe` ("Chequered", SessionChequered, "Bandera a cuadros", False, True)

  -- Los minutos en que OpenF1 vuelve sin estado: la sesión es la que el feed ya dio
  -- por finalizada, y eso se oyó.
  describe "inheritFinalised" $ do
    let quali meeting st =
          (namedSession "Qualifying" "Qualifying" meeting) { siState = st }
        kept = quali "Bahrain Grand Prix" (Just finalisedHeard')
        fresh = quali "Bahrain Grand Prix"

    it "la misma sesión sin estado hereda la finalizada que dijo el feed" $
      inheritFinalised (Just kept) (fresh Nothing)
        `shouldBe` fresh (Just finalisedHeard')

    it "gana a la deducida del calendario, así que no lleva asterisco" $
      inheritFinalised (Just kept) (fresh (Just (StateReading SessionFinalised Derived)))
        `shouldBe` fresh (Just finalisedHeard')

    it "otra sesión no hereda nada" $
      let practice = kept { siType = "Practice", siName = "Practice 3" }
       in inheritFinalised (Just practice) (fresh Nothing) `shouldBe` fresh Nothing

    it "otro gran premio no hereda; uno en blanco no desempata y hereda" $
      map (\m -> inheritFinalised (Just kept) (quali m Nothing))
          ["Azerbaijan Grand Prix", ""]
        `shouldBe`
          [quali "Azerbaijan Grand Prix" Nothing, quali "" (Just finalisedHeard')]

    it "lo guardado sin finalizar, o finalizado por deducción, no deja nada" $
      -- Se siembra también el caso que sí hereda, para que la aserción no pase con la
      -- función rota en el sentido de no heredar nunca.
      map (\st -> inheritFinalised (Just (quali "Bahrain Grand Prix" st)) (fresh Nothing))
          [ Just (StateReading SessionStarted Heard)
          , Just (StateReading SessionFinalised Derived)
          , Just finalisedHeard'
          ]
        `shouldBe` [fresh Nothing, fresh Nothing, fresh (Just finalisedHeard')]

    it "un estado oído de la propia sesión no se toca, y sin nada guardado tampoco" $
      ( inheritFinalised (Just kept) (fresh (Just (StateReading SessionStarted Heard)))
      , inheritFinalised Nothing (fresh Nothing)
      )
        `shouldBe` (fresh (Just (StateReading SessionStarted Heard)), fresh Nothing)

    it "aplicarlo dos veces es aplicarlo una" $
      -- Es lo que pasa en cada tic del reloj: lo que heredó se guarda y vuelve a ser
      -- lo guardado del tic siguiente.
      let once = inheritFinalised (Just kept) (fresh Nothing)
       in inheritFinalised (Just once) once `shouldBe` once

  -- El freno a OpenF1. Su número sale del presupuesto que el propio servicio publica
  -- en su rechazo —30 peticiones por minuto—, y lo que se ancla aquí es la cuenta,
  -- no solo el número: cambiar el hueco o el ritmo de la página tiene que seguir
  -- cabiendo.
  describe "openf1MinGap y stillRecent" $ do
    it "con la caja vacía y la fuente rechazando, el gasto cabe en el presupuesto" $
      -- Es el único camino en que el endpoint sale a la red. Sin freno, cada
      -- pregunta de la página reintenta: seis por minuto, de 1 a 5 peticiones cada
      -- una, hasta 30 por minuto con una sola pantalla. Con freno, la página solo
      -- puede saltarse preguntas enteras, así que los intentos caen cada 20 s.
      let poll      = liveRefreshSeconds
          gap       = ceiling openf1MinGap :: Int
          period    = until (>= gap) (+ poll) poll
          tries     = 60 `div` period
          worstCase = 5 * tries
       in (period, tries, worstCase <= 30) `shouldBe` (20, 3, True)

    it "el intento vale mientras no haya pasado el hueco, y el borde ya no" $
      map (\s -> stillRecent (addUTCTime s raceStartsAt) raceStartsAt) [0, 10, 14.9, 15, 20]
        `shouldBe` [True, True, True, False, False]

    it "un instante del futuro no vale: el reloj que retrocede deja intentarlo" $
      -- Darlo por reciente dejaría de intentarlo durante todo lo que el reloj haya
      -- retrocedido, y la pantalla se quedaría sin su oportunidad de tener dato.
      stillRecent raceStartsAt (addUTCTime 5 raceStartsAt) `shouldBe` False

  -- La simétrica de `freezeClock`: aquél para el reloj porque la fuente no contestó;
  -- éste lo pone al día porque no hacía falta preguntar y se sabe cuánto ha pasado.
  describe "advanceClock" $ do
    it "descuenta lo transcurrido de un reloj que anda" $
      advanceClock 12 raceSessionFixture
        `shouldBe` raceSessionFixture { siClock = Just (SessionClock 5388 True) }

    it "con la sesión detenida no descuenta nada: bandera roja" $
      -- El feed publica el reloj parado; descontarle inventaría que el tiempo corre.
      let stopped = raceSessionFixture { siClock = Just (SessionClock 5400 False) }
       in advanceClock 12 stopped `shouldBe` stopped

    it "no baja de cero" $
      advanceClock 12 (raceSessionFixture { siClock = Just (SessionClock 5 True) })
        `shouldBe` raceSessionFixture { siClock = Just (SessionClock 0 True) }

    it "sin reloj no inventa uno, y un transcurrido negativo no suma tiempo" $
      [ advanceClock 12 (raceSessionFixture { siClock = Nothing })
      , advanceClock (-30) raceSessionFixture
      ]
        `shouldBe` [raceSessionFixture { siClock = Nothing }, raceSessionFixture]

    it "cuenta segundos enteros, sin redondear hacia arriba" $
      -- El restante se publica en segundos; restar 13 por 12,9 s adelantaría el
      -- reloj respecto al de la fuente.
      advanceClock 12.9 raceSessionFixture
        `shouldBe` raceSessionFixture { siClock = Just (SessionClock 5388 True) }

  -- La otra fuente que sabe de qué sesión habla. Los fixtures son las respuestas
  -- REALES medidas el 2026-09-15, no formas inventadas: lo que se prueba incluye que
  -- el decode ignore los campos que no modela, y eso solo lo ancla la respuesta
  -- entera.
  describe "Of1Session y Of1Meeting" $ do
    it "decodifica /sessions e ignora las ocho claves que no modela" $
      tryOf1Sessions openF1SessionArray
        `shouldBe` Right
          [Of1Session "Race" "Race" 1294 raceStartsAt raceEndsAt (Just "Madring") (Just 7200)]

    it "una sesión sin circuito entra igual, sin circuito" $
      -- Medido el 2026-09-23: las 131 sesiones de 2026 lo traen. Si un día falta,
      -- perder la sesión entera por él sería peor que enseñarla sin circuito.
      fmap (map osCircuit) (tryOf1Sessions openF1SessionNoCircuit)
        `shouldBe` Right [Nothing]

    it "el desfase se lee en segundos, y uno al oeste sale negativo" $
      fmap (map osGmtOffset) (tryOf1Sessions (withGmtOffset "\"-04:00:00\""))
        `shouldBe` Right [Just (-14400)]

    it "un desfase que no se lee, que no es texto o que es null no impide leer la sesión" $
      map (fmap (map osGmtOffset) . tryOf1Sessions . withGmtOffset) ["\"x\"", "7200", "null"]
        `shouldBe` replicate 3 (Right [Nothing])

    it "una sesión sin desfase entra igual, sin desfase" $
      fmap (map osGmtOffset) (tryOf1Sessions openF1SessionNoCircuit)
        `shouldBe` Right [Nothing]

    it "decodifica /meetings, que es de donde sale el nombre del gran premio" $
      -- `/sessions` trae la clave del gran premio pero NO su nombre. Medido: lo más
      -- parecido que tiene son `location` y `country_name`, y ninguno es el nombre.
      tryOf1Meetings openF1MeetingArray
        `shouldBe` Right [Of1Meeting 1294 "Spanish Grand Prix"]

    it "una sesión sin tipo tumba la lista, y eso es lo que se quiere" $
      -- Al contrario que las banderas de `Of1Result`, aquí no hay default
      -- semánticamente correcto: una sesión de tipo vacío no existe. El fallo sube
      -- hasta el `try` del `Context` y sale como «no se sabe», sin tocar la tabla.
      tryOf1Sessions openF1SessionNoType `shouldSatisfy` isLeft

    it "ni sin hora de arranque, que es de lo que cuelga la ventana" $
      tryOf1Sessions openF1SessionNoStart `shouldSatisfy` isLeft

    it "ni sin hora de fin, que es de lo que cuelga el estado deducido" $
      tryOf1Sessions openF1SessionNoEnd `shouldSatisfy` isLeft

    it "la hora de fin llega con su desplazamiento, igual que la de arranque" $
      -- El fixture ya traía `date_end` desde que se escribió, a la espera de que al
      -- tipo le llegara el turno. Le llegó.
      fmap (map osEnd) (tryOf1Sessions openF1SessionArray)
        `shouldBe` Right [raceEndsAt]

    it "y un gran premio sin nombre, igual" $
      tryOf1Meetings openF1MeetingNoName `shouldSatisfy` isLeft

    it "ni sin clave, que es por donde se junta con sus sesiones" $
      tryOf1Meetings openF1MeetingNoKey `shouldSatisfy` isLeft

    it "la hora de arranque llega con el desplazamiento que OpenF1 emite" $
      -- `date_start` viene como «…T13:00:00+00:00» y no con la Z, así que lo que se
      -- afirma es que el decode lee ese desplazamiento y no lo ignora.
      fmap (map osStart) (tryOf1Sessions openF1SessionArray)
        `shouldBe` Right [raceStartsAt]

  describe "parseGmtOffset" $ do
    it "lee horas, minutos y segundos, con signo o sin él" $
      map parseGmtOffset ["02:00:00", "-04:00:00", "+05:30:00"]
        `shouldBe` [Just 7200, Just (-14400), Just 19800]

    it "lo que no es hh:mm:ss no se lee" $
      map parseGmtOffset ["", "2h"] `shouldBe` [Nothing, Nothing]

  describe "openf1Session" $ do
    it "lleva el desfase de la sesión a siGmtOffset tal cual" $
      map
        (\off ->
           siGmtOffset
             (openf1Session
                raceStartsAt
                (Of1Session "Race" "Race" 1294 raceStartsAt raceEndsAt Nothing off)
                ""))
        [Just 7200, Just (-14400), Nothing]
        `shouldBe` [Just 7200, Just (-14400), Nothing]

    it "sirve tipo, nombre, gran premio y circuito, y deja vacío lo que OpenF1 no publica" $
      -- Las vueltas y el reloj no son un degradado: OpenF1 no los emite. El estado
      -- queda vacío aquí porque se pregunta con la sesión rodando, que es justo el
      -- borde en el que no se deduce nada.
      openf1Session
        (addUTCTime (60 * 60) raceStartsAt)
        (Of1Session "Race" "Race" 1294 raceStartsAt raceEndsAt (Just "Madring") Nothing)
        "Spanish Grand Prix"
        `shouldBe` SessionInfo
          { siType    = "Race"
          , siName    = "Race"
          , siMeeting = "Spanish Grand Prix"
          , siCircuit = Just "Madring"
          , siGmtOffset = Nothing
          , siState   = Nothing
          , siLaps    = Nothing
          , siClock   = Nothing
          , siPart    = Nothing
          , siTrack   = Nothing
          , siCountdown = Nothing
          , siStart   = Nothing
          , siEntries = []
          , siCutOffTime = Nothing
          }

    it "pasado el margen sí dice que acabó, y lo dice MARCADO como deducido" $
      -- La marca es lo único que separa esto de un `Finalised` oído del feed. Sin
      -- ella, el día que se repitan sesiones pasadas todas serían deducidas y nadie
      -- podría notarlo.
      siState
        (openf1Session
           (addUTCTime (4 * 3600) raceEndsAt)
           (Of1Session "Race" "Race" 1294 raceStartsAt raceEndsAt Nothing Nothing)
           "")
        `shouldBe` Just (StateReading SessionFinalised Derived)

    it "y en el borde sigue siendo «no se sabe», que es donde la medición manda" $
      -- Medido sobre la carrera 11369: arrancó cuatro minutos después de su
      -- `date_start` y acabó trece antes de su `date_end`, así que la deducción
      -- miente justo ahí. El hueco del tipo se conserva para ese tramo.
      map
        (\t ->
           siState
             (openf1Session
                t
                (Of1Session "Race" "Race" 1294 raceStartsAt raceEndsAt Nothing Nothing)
                ""))
        [raceStartsAt, raceEndsAt, addUTCTime (3 * 3600) raceEndsAt]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "sin gran premio la sesión se sirve igual, con el nombre en blanco" $
      -- `/meetings` puede devolver el arreglo vacío, y desde el 2026-09-18 la caja
      -- del `Env` puede no tener la clave. El tipo y el nombre siguen diciendo de
      -- qué se habla, así que perder la sesión entera sería peor.
      openf1Session
        (addUTCTime (30 * 60) raceStartsAt)
        (Of1Session "Qualifying" "Qualifying" 1294 raceStartsAt raceEndsAt Nothing Nothing)
        ""
        `shouldBe` SessionInfo
          { siType    = "Qualifying"
          , siName    = "Qualifying"
          , siMeeting = ""
          , siCircuit = Nothing
          , siGmtOffset = Nothing
          , siState   = Nothing
          , siLaps    = Nothing
          , siClock   = Nothing
          , siPart    = Nothing
          , siTrack   = Nothing
          , siCountdown = Nothing
          , siStart   = Nothing
          , siEntries = []
          , siCutOffTime = Nothing
          }

  -- Cómo el backend guarda el calendario de @\/fastf1\/calendar\/{año}@: cada sesión
  -- con su ronda y su gran premio, sin las que ya acabaron.
  describe "schedule" $ do
    it "decodifica la respuesta del microservicio, con las horas en UTC" $
      eitherDecodeStrict
          (BC.pack
             "[{\"name\":\"Practice 1\",\"round\":17,\"grand_prix\":\"Azerbaijan Grand Prix\",\
             \\"start\":\"2026-09-24T08:30:00Z\",\"end\":\"2026-09-24T09:30:00Z\"}]")
        `shouldBe` Right
          [FastF1CalendarSession "Practice 1" 17 "Azerbaijan Grand Prix" bakuP1 bakuP1End]

    it "lleva la ronda a ssMeeting y el gran premio de cada sesión al suyo" $
      -- Dos grandes premios distintos y en orden cruzado respecto a las horas: un campo
      -- cruzado con otro o un nombre tomado del primero no pasarían.
      schedule (addUTCTime (-3600) raceStartsAt)
          [ FastF1CalendarSession "Practice 1" 17 "Azerbaijan Grand Prix" bakuP1       bakuP1End
          , FastF1CalendarSession "Race"       15 "Spanish Grand Prix"    raceStartsAt raceEndsAt
          ]
        `shouldBe` [ ScheduledSession "Practice 1" 17 "Azerbaijan Grand Prix" bakuP1       bakuP1End
                   , ScheduledSession "Race"       15 "Spanish Grand Prix"    raceStartsAt raceEndsAt
                   ]

    it "quita las que acabaron, y la que acaba justo ahora aún no" $
      -- El fin es inclusivo: a su hora exacta la sesión sigue; un segundo después, no.
      map (map ssName . (`schedule` [ FastF1CalendarSession "Race" 15 "Spanish Grand Prix" raceStartsAt raceEndsAt
                                    , FastF1CalendarSession "Practice 1" 17 "Azerbaijan Grand Prix" bakuP1 bakuP1End
                                    ]))
          [raceEndsAt, addUTCTime 1 raceEndsAt, addUTCTime 1 bakuP1End]
        `shouldBe` [["Race", "Practice 1"], ["Practice 1"], []]

    it "conserva el orden de entrada" $
      -- Ordenar por hora es decisión de quien busque «la siguiente».
      map ssStart
          (schedule (addUTCTime (-3600) raceStartsAt)
             [ FastF1CalendarSession "Practice 1" 17 "Azerbaijan Grand Prix" bakuP1       bakuP1End
             , FastF1CalendarSession "Race"       15 "Spanish Grand Prix"    raceStartsAt raceEndsAt
             ])
        `shouldBe` [bakuP1, raceStartsAt]

  -- Qué años se piden: el de la hora dada y, solo si ése ya no trae ninguna sesión
  -- sin acabar, el siguiente. El par lleva los años pedidos, en orden.
  describe "upcomingSchedule" $ do
    let decemberNow = UTCTime (fromGregorian 2026 12 14) 0
        abuDhabi    = FastF1CalendarSession "Race" 24 "Abu Dhabi Grand Prix"
                        (UTCTime (fromGregorian 2026 12 6) (13 * 3600))
                        (UTCTime (fromGregorian 2026 12 6) (15 * 3600))
        australia   = FastF1CalendarSession "Practice 1" 1 "Australian Grand Prix"
                        (UTCTime (fromGregorian 2027 3 5) (1 * 3600 + 30 * 60))
                        (UTCTime (fromGregorian 2027 3 5) (2 * 3600 + 30 * 60))
        calendars y = ([y :: Integer], case y of
                         2026 -> [abuDhabi]
                         2027 -> [australia]
                         _    -> [])
        finished y = ([y :: Integer], if y == 2026 then [abuDhabi] else [])

    it "con el año acabado pide el siguiente y da sus sesiones" $
      fmap (map ssGrandPrix) (upcomingSchedule calendars calendars decemberNow)
        `shouldBe` ([2026, 2027], ["Australian Grand Prix"])

    it "con sesiones sin acabar en su año no pide el siguiente" $
      -- Control: el mismo calendario, una semana antes de Abu Dabi.
      fmap (map ssGrandPrix)
          (upcomingSchedule calendars calendars (UTCTime (fromGregorian 2026 11 30) 0))
        `shouldBe` ([2026], ["Abu Dhabi Grand Prix"])

    it "si el siguiente tampoco trae ninguna, da la lista vacía y no pide un tercero" $
      fmap (map ssGrandPrix)
          (upcomingSchedule finished finished decemberNow)
        `shouldBe` ([2026, 2027], [])

    it "pide el año en curso con la primera petición y el siguiente con la segunda" $
      upcomingSchedule (\y -> ([("este" :: T.Text, y)], [abuDhabi])) (\y -> ([("siguiente", y)], [australia]))
          decemberNow
        `shouldBe` ([("este", 2026), ("siguiente", 2027)], schedule decemberNow [australia])

  -- El fallo de la petición del año siguiente cuenta como un calendario vacío; el del
  -- año en curso sigue saliendo como excepción.
  describe "LiveContext.fetchUpcoming" $ do
    let decemberNow = UTCTime (fromGregorian 2026 12 14) 0
        abuDhabi    = FastF1CalendarSession "Race" 24 "Abu Dhabi Grand Prix"
                        (UTCTime (fromGregorian 2026 12 6) (13 * 3600))
                        (UTCTime (fromGregorian 2026 12 6) (15 * 3600))
        bahrain     = FastF1CalendarSession "Race" 1 "Bahrain Grand Prix"
                        (UTCTime (fromGregorian 2026 12 20) (15 * 3600))
                        (UTCTime (fromGregorian 2026 12 20) (17 * 3600))
        failing y = throwIO (ErrorCall ("503 en " <> show (y :: Integer)))

    it "si el año siguiente falla, queda el calendario del año en curso, y ése se pidió" $ do
      asked <- newIORef []
      let fetch y = do
            atomicModifyIORef' asked (\ys -> (ys <> [y], ()))
            if y == 2026 then pure [abuDhabi] else failing y
      sessions <- LiveContext.fetchUpcoming fetch decemberNow
      years <- readIORef asked
      (years, sessions) `shouldBe` ([2026, 2027], [])

    it "con sesiones sin acabar en su año no pide el siguiente, aunque fallaría" $
      -- Control: lo que queda del año en curso llega entero.
      LiveContext.fetchUpcoming (\y -> if y == 2026 then pure [bahrain] else failing y) decemberNow
        `shouldReturn` schedule decemberNow [bahrain]

    it "si falla el año en curso, falla entero" $
      LiveContext.fetchUpcoming (\y -> if y == 2026 then failing y else pure [bahrain]) decemberNow
        `shouldThrow` (== ErrorCall "503 en 2026")

  -- Lo que sirve `/api/calendar` y lee el comando del automatismo.
  describe "calendarEntries" $ do
    it "lleva cada campo al suyo y conserva el orden, que no es el de las horas" $
      -- Dos sesiones con nombres, grandes premios y horas distintos y en orden
      -- cruzado: un campo cruzado con otro o una lista reordenada no pasarían.
      calendarEntries
          [ ScheduledSession "Race"       1294 "Spanish Grand Prix" raceStartsAt raceEndsAt
          , ScheduledSession "Practice 1" 1295 ""                   bakuP1       bakuP1End
          ]
        `shouldBe` [ CalendarEntry "Race"       "Spanish Grand Prix" raceStartsAt raceEndsAt
                   , CalendarEntry "Practice 1" ""                   bakuP1       bakuP1End
                   ]

    it "lo que manda el servidor es lo que decodifica el comando" $
      -- El mismo tipo en los dos extremos: si 'ToJSON' y 'FromJSON' dejaran de ser
      -- simétricos, el comando leería otras horas que las que tiene la instancia.
      let entries =
            [ CalendarEntry "Practice 1" "United States Grand Prix" bakuP1 bakuP1End
            , CalendarEntry "Race"       ""                         raceStartsAt raceEndsAt
            ]
       in eitherDecode (encode entries) `shouldBe` Right entries

  -- El índice que el `Env` guarda para no volver a preguntar por una clave de gran premio.
  describe "meetingNames" $ do
    it "indexa por clave, que es por donde se busca en los dos consumidores" $
      meetingNames
        [ Of1Meeting 1295 "Azerbaijan Grand Prix"
        , Of1Meeting 1294 "Spanish Grand Prix"
        ]
        `shouldBe` Map.fromList
          [(1294, "Spanish Grand Prix"), (1295, "Azerbaijan Grand Prix")]

    it "sin grandes premios da el índice vacío, que es «no se sabe ninguno»" $
      -- Es lo que hay al arrancar el proceso, y lo que hace que se pregunte.
      meetingNames [] `shouldBe` Map.empty

  -- Qué enseña la mitad derecha de la banda. Cada caso sale de una decisión distinta
  -- y por eso hay uno por cada una, más los controles que impiden que pasen por el
  -- motivo equivocado.
  describe "upNext" $ do
    it "sin calendario dice que aún no se sabe" $
      -- El estado con el que arranca el proceso, y dura lo que tarde la primera
      -- petición del calendario.
      upNext bakuLongBefore (Just (stateOf SessionFinalised)) []
        `shouldBe` NextUnknown

    it "con la sesión rodando, calla y le deja el ancho" $
      upNext bakuLongBefore (Just (stateOf SessionStarted)) bakuWeekend
        `shouldBe` NextSilent

    it "y un estado que no se reconoce cuenta como rodando" $
      -- El mismo criterio que `sessionIsLive`: lo desconocido sigue dando directo,
      -- así que tampoco es momento de hablar de la siguiente.
      upNext bakuLongBefore (Just (stateOf (SessionUnknown "Warmup"))) bakuWeekend
        `shouldBe` NextSilent

    it "con la sesión aún sin empezar, cuenta a ELLA y sin etiqueta" $
      -- Desde que se le pregunta, el feed enseña la sesión sin empezar, así que este
      -- caso se ve de verdad. Lo que hace falta saber entonces es cuándo arranca lo que
      -- se está mirando, no lo de después — y nombrarlo sobraría: ya está al lado.
      upNext bakuInLead (Just (stateOf SessionInactive)) bakuWeekend
        `shouldBe` NextStartsIn (10 * 60)

    it "acabada, cuenta a la siguiente y la nombra por su gran premio" $
      -- Fuera del fin de semana la izquierda dice otro gran premio, así que el de la
      -- derecha es información nueva.
      upNext raceEndsAt (Just (stateOf SessionFinalised)) bakuWeekend
        `shouldBe` NextAfter "Azerbaijan Grand Prix" (10 * 86400 + 17 * 3600 + 30 * 60)

    it "pero DENTRO de su fin de semana la nombra por la sesión, no repitiendo el GP" $
      -- Si la izquierda ya dice «Azerbaijan Grand Prix», repetirlo a la derecha no
      -- diría nada que no estuviera en pantalla; el nombre de la sesión sí.
      upNext
        bakuDuringP1
        (Just (sessionAt "Azerbaijan Grand Prix" SessionFinalised))
        bakuWeekend
        `shouldBe` NextAfter "Practice 2" (3 * 3600)

    it "sin estado conocido también cuenta a la siguiente" $
      -- Es el caso de OpenF1 en el borde, donde `derivedState` calla: no saber en qué
      -- punto está no es saber que está rodando.
      upNext raceEndsAt (Just (stateless "Spanish Grand Prix")) bakuWeekend
        `shouldBe` NextAfter "Azerbaijan Grand Prix" (10 * 86400 + 17 * 3600 + 30 * 60)

    it "coge la de arranque más próximo, no la primera de la lista" $
      -- El control del orden: el calendario llega ordenado, pero depender de eso
      -- ataría esto a una promesa de OpenF1 que nadie ha comprobado.
      upNext bakuLongBefore (Just (stateOf SessionFinalised)) (reverse bakuWeekend)
        `shouldBe` NextAfter "Azerbaijan Grand Prix" (90 * 60)

    it "y descarta las que ya arrancaron" $
      -- Con P1 ya empezada, la siguiente es P2 y no ella misma.
      upNext bakuDuringP1 (Just (stateOf SessionFinalised)) bakuWeekend
        `shouldBe` NextAfter "Azerbaijan Grand Prix" (3 * 3600)

    it "sin nombre de gran premio se cae al de la sesión, que siempre hay" $
      -- `/meetings` puede no haber contestado. Sin etiqueta la cuenta atrás no diría
      -- a qué cuenta.
      upNext bakuLongBefore (Just (stateOf SessionFinalised)) namelessWeekend
        `shouldBe` NextAfter "Practice 1" (90 * 60)

  -- El margen de la hora de FIN, simétrico de `feedWindowLead`. Sale de multiplicar
  -- la duración prevista, así que los dos números que ya estaban decididos no se
  -- escriben en ningún sitio: se comprueba que salgan.
  describe "endMargin" $ do
    it "reproduce los dos números ya decididos sin tenerlos escritos" $
      -- 3 h para una carrera de 120 min y 45 min para unas prácticas de 60.
      [endMargin "Race" (120 * 60), endMargin "Practice 1" (60 * 60)]
        `shouldBe` [3 * 3600, 45 * 60]

    it "el Sprint coge el margen corto aunque su TIPO sea Race" $
      -- El caso que la regla por tipo se comía, y está medido: el `session_type` del
      -- Sprint es `"Race"`, así que por tipo se llevaría 3 h siendo de 60 min. El
      -- nombre es lo que los distingue, y es además lo que la banda ya enseña.
      endMargin "Sprint" (60 * 60) `shouldBe` 45 * 60

    it "y la Sprint Qualifying, con su duración propia de 44 min" $
      -- Otra medida del calendario real: no dura los 60 de una clasificación larga.
      endMargin "Sprint Qualifying" (44 * 60) `shouldBe` 33 * 60

    it "el nombre se compara recortado y en minúsculas" $
      -- Mismo criterio que `sessionStateFrom`: un valor de cable atraviesa cosas que
      -- no controlamos.
      map (\n -> endMargin n (120 * 60)) ["Race", "race", "  RACE  "]
        `shouldBe` replicate 3 (3 * 3600)

    it "el suelo tapa una duración ridícula, y también una negativa" $
      -- Ninguna de las dos está observada —las 45 sesiones publicadas van de 44 a
      -- 120 min—: son cotas de cordura sobre un calendario que no controlamos.
      map (endMargin "Practice 1") [5 * 60, 0, negate (60 * 60)]
        `shouldBe` replicate 3 (30 * 60)

    it "y el techo tapa una absurdamente larga" $
      endMargin "Race" (24 * 3600) `shouldBe` 4 * 3600

  describe "derivedState" $ do
    it "no dice nada mientras no se cruce el margen, NI JUSTO AL CRUZARLO" $
      -- El borde es lo que esta función existe para no cruzar: la carrera acaba a
      -- las 15:00 previstas, el margen son 3 h, y a las 18:00 en punto todavía no se
      -- afirma nada. Un segundo después, sí.
      map
        (\t -> derivedState t (scheduled "Race" "Race" raceStartsAt raceEndsAt))
        [ raceStartsAt
        , raceEndsAt
        , addUTCTime (3 * 3600) raceEndsAt
        , addUTCTime (3 * 3600 + 1) raceEndsAt
        ]
        `shouldBe` [Nothing, Nothing, Nothing, Just SessionFinalised]

    it "solo deduce que acabó, nunca que empezó ni que está rodando" $
      -- Entre el arranque y el fin previstos no se dice nada, y no es un hueco sin
      -- rellenar: está medido que ahí las horas mienten —la 11369 arrancó cuatro
      -- minutos tarde—, así que afirmar sería inventar.
      derivedState
        (addUTCTime (60 * 60) raceStartsAt)
        (scheduled "Race" "Race" raceStartsAt raceEndsAt)
        `shouldBe` Nothing

    it "el Sprint se da por acabado antes de que empiece la sesión siguiente" $
      -- El caso concreto de Singapur, medido el 2026-09-17: el Sprint acaba a las
      -- 10:00 y la clasificación siguiente empieza a las 13:00. Con el margen por
      -- tipo la banda se pasaría esas tres horas sin poder decir que acabó, y al
      -- poder decirlo ya habría empezado otra sesión.
      derivedState
        (addUTCTime (60 * 60) sprintEndsAt)
        (scheduled "Race" "Sprint" sprintStartsAt sprintEndsAt)
        `shouldBe` Just SessionFinalised

    it "y la carrera larga NO, con ese mismo retraso" $
      -- El control negativo del caso de arriba: si las dos se dieran por acabadas a
      -- la hora, el test anterior pasaría sin que el nombre discriminara nada.
      derivedState
        (addUTCTime (60 * 60) raceEndsAt)
        (scheduled "Race" "Race" raceStartsAt raceEndsAt)
        `shouldBe` Nothing

  -- El único caso de la suite que mira un parámetro de salida en vez de un dato de
  -- entrada. Existe porque el fallo que ancla no se ve leyendo el código ni
  -- ejecutando las otras pruebas: la URL la construye `req`, y una forma mal armada
  -- vuelve como 404 que el `Context` se traga.
  describe "endsAfter" $
    it "pega el operador al valor, sin un = entre medias" $
      -- Con `("date_end>=" =:)` sale `date_end%3E%3D=2026-…` y OpenF1 responde
      -- 404 «No results found», así que el calendario no llega nunca y la ventana
      -- del feed no se cierra jamás. Medido el 2026-09-15 contra las dos formas.
      queryParamToList (endsAfter "2026-09-24T08:30:00Z")
        `shouldBe` [("date_end>=2026-09-24T08:30:00Z", Nothing)]

  -- La línea que deja cada petición a OpenF1: una petición, una línea, para poder
  -- contarlas y ver cuáles rechaza la fuente.
  describe "requestLine" $ do
    it "una buena: instante con milisegundos, ruta con parámetros, código y duración" $
      requestLine fetchInstant "position" latest 0.7984 (Answered 200 "")
        `shouldBe`
          "2026-09-11T14:03:22.123Z [openf1] position?session_key=latest 200 0.798 s"

    it "un rechazo lleva su texto" $
      requestLine fetchInstant "intervals" latest 0.471
        (Answered 404 "{\"detail\":\"No results found.\"}")
        `shouldBe`
          "2026-09-11T14:03:22.123Z [openf1] intervals?session_key=latest 404 0.471 s: \
          \{\"detail\":\"No results found.\"}"

    it "sin código, --- y la causa" $
      requestLine fetchInstant "position" latest 5.0021 (Unanswered "ResponseTimeout")
        `shouldBe`
          "2026-09-11T14:03:22.123Z [openf1] position?session_key=latest --- 5.002 s: \
          \ResponseTimeout"

    it "un parámetro sin valor sale pegado, como lo manda req" $
      requestLine fetchInstant "sessions"
        (queryParamToList (endsAfter "2026-09-24T08:30:00Z")) 0.5 (Answered 200 "")
        `shouldBe`
          "2026-09-11T14:03:22.123Z [openf1] sessions?date_end>=2026-09-24T08:30:00Z \
          \200 0.500 s"

    it "sin parámetros, la ruta sola" $
      requestLine fetchInstant "drivers" [] 0.5 (Answered 200 "")
        `shouldBe` "2026-09-11T14:03:22.123Z [openf1] drivers 200 0.500 s"

    it "la de Jolpica, con su etiqueta y la ruta tras ergast/f1, con la barra final" $
      PublicApi.requestLine "jolpica" fetchInstant
        (jolpicaRoute (standingsUrl ["2026", "15"] "driverStandings")) [] 0.432 (Answered 200 "")
        `shouldBe` "2026-09-11T14:03:22.123Z [jolpica] 2026/15/driverStandings/ 200 0.432 s"

    it "siempre una línea: los saltos del texto se vuelven espacios" $
      requestLine fetchInstant "laps" [] 1 (Answered 429 "{\n\"detail\": \"x\"\n}")
        `shouldBe` "2026-09-11T14:03:22.123Z [openf1] laps 429 1.000 s: { \"detail\": \"x\" }"

    it "el texto se corta a 200 caracteres" $
      requestLine fetchInstant "laps" [] 1 (Answered 500 (BC.replicate 300 'x'))
        `shouldBe`
          "2026-09-11T14:03:22.123Z [openf1] laps 500 1.000 s: " <> T.replicate 200 "x"

  -- Qué sale sin OPENF1_LOG: los fallos, salvo el 404 con el que OpenF1 dice que aún
  -- no hay datos (/intervals fuera de carrera lo da en cada refresco).
  describe "alwaysWritten" $ do
    it "una buena, no" $
      alwaysWritten (Answered 200 "") `shouldBe` False

    it "el 404, no" $
      alwaysWritten (Answered 404 "{\"detail\":\"No results found.\"}") `shouldBe` False

    it "el 429, sí" $
      alwaysWritten (Answered 429 "") `shouldBe` True

    it "un 5xx, sí" $
      alwaysWritten (Answered 503 "") `shouldBe` True

    it "sin respuesta, sí" $
      alwaysWritten (Unanswered "ResponseTimeout") `shouldBe` True

  describe "answerOf" $ do
    it "techo vencido: solo el motivo, sin la petición que arrastra la excepción" $
      answerOf
        (VanillaHttpException
           (Client.HttpExceptionRequest Client.defaultRequest Client.ResponseTimeout))
        `shouldBe` Unanswered "ResponseTimeout"

    it "un 200 que no se deja leer: el texto de aeson" $
      answerOf (JsonHttpException "Error in $: expected Array")
        `shouldBe` Unanswered "Error in $: expected Array"

  -- El freno de OpenF1: 3 salidas por ventana de 1,2 s. Las horas van de la más
  -- reciente a la más vieja, como las guarda el freno.
  describe "brakeWait" $ do
    let ago s = addUTCTime (negate s) fetchInstant
    it "sin salidas previas, sale ya" $
      brakeWait fetchInstant [] `shouldBe` 0

    it "con dos en la ventana, la tercera sale ya" $
      brakeWait fetchInstant [ago 0.16, ago 0.34] `shouldBe` 0

    it "con tres en la ventana, espera a que la más vieja salga de ella" $
      -- Un refresco del directo: drivers, position e intervals salen en 0,34 s, y
      -- laps espera hasta 1,2 s después de drivers.
      brakeWait fetchInstant [ago 0.16, ago 0.34, ago 0.5] `shouldBe` 0.7

    it "si la más vieja de las tres ya salió de la ventana, sale ya" $
      brakeWait fetchInstant [ago 0.2, ago 0.4, ago 1.3] `shouldBe` 0

    it "una hora del futuro (reloj que retrocede) no espera más que la ventana" $
      brakeWait fetchInstant [ago (-10), ago (-11), ago (-12)] `shouldBe` brakeWindow

  -- Los reintentos de req también pasan por el freno. El GET va directo con
  -- 'openf1Config', sin 'fetchListWith', así que el freno solo apunta los reintentos.
  describe "openf1Config" $ do
    let probe status = statusServer status $ \p hits -> do
          brake <- newMVar []
          config <- openf1Config brake
          _ <- try (Req.runReq config $
                 Req.req Req.GET (Req.http "127.0.0.1") Req.NoReqBody Req.ignoreResponse (Req.port p))
                 :: IO (Either HttpException Req.IgnoreResponse)
          (,) <$> readMVar hits <*> (length <$> readMVar brake)

    it "un 504 se intenta 3 veces y cada reintento espera su turno" $
      probe "504 Gateway Timeout" `shouldReturn` (3, 2)

    it "control: un 200 sale una vez y no pide turno" $
      probe "200 OK" `shouldReturn` (1, 0)

  -- Los dos bucles de req —el de los status y el de los techos vencidos— comparten la
  -- cuenta: 3 intentos en total también cuando se mezclan.
  describe "publicApiConfig: 3 intentos en total" $ do
    let attempts every = mixedServer every $ \p hits -> do
          config <- publicApiConfig
          _ <- try (Req.runReq config $
                 Req.req Req.GET (Req.http "127.0.0.1") Req.NoReqBody Req.ignoreResponse
                   (Req.port p <> Req.responseTimeout 300000))
                 :: IO (Either HttpException Req.IgnoreResponse)
          readMVar hits
    it "todas callan: 3 techos vencidos" $ attempts 0 `shouldReturn` 3
    it "todas dan 504" $ attempts 1 `shouldReturn` 3
    it "callan dos y la tercera da 504, en bucle" $ attempts 3 `shouldReturn` 3

  -- Cuándo merece la pena pedirle la foto al feed, que cuesta 16-23 s. Todos los
  -- casos son sobre instantes fijos y sin reloj real: la función es pura justo para
  -- que esto se pueda afirmar sin levantar red ni esperar a un fin de semana.
  describe "feedWindowOpen" $ do
    it "sin calendario se pregunta: no saber no es saber que no hay nada" $
      -- Es el estado del proceso recién arrancado, y el de un backend que reinicia
      -- durante una sesión, cuando OpenF1 responde 401 y no puede decirle la hora.
      -- El precio es la foto; el beneficio, no perder el directo.
      feedWindowOpen bakuDuringP1 [] Nothing `shouldBe` True

    it "con la sesión aún lejos, no se pregunta" $
      -- Hora y media antes de Bakú P1, con la ventana aún sin abrir.
      feedWindowOpen bakuLongBefore [bakuP1, bakuP2] Nothing `shouldBe` False

    it "dentro del margen, antes de la hora prevista, ya se pregunta" $
      -- Diez minutos antes, dentro del margen.
      feedWindowOpen bakuInLead [bakuP1, bakuP2] Nothing `shouldBe` True

    it "justo en la apertura ya se pregunta, no un instante después" $
      -- La frontera cae del lado de preguntar: el criterio es «ya llegó», no «pasó
      -- de sobra». Se escribe con la constante y no con el número para que moverla
      -- no deje este caso afirmando otra cosa.
      feedWindowOpen
        (addUTCTime (negate feedWindowLead) bakuP1)
        [bakuP1]
        Nothing
        `shouldBe` True

    it "con la sesión rodando y sin señal de fin, sigue abierta" $
      feedWindowOpen bakuDuringP1 [bakuP1, bakuP2] Nothing `shouldBe` True

    it "vista la finalización, se cierra" $
      feedWindowOpen bakuAfterP1 [bakuP1, bakuP2] (Just bakuP1Finalised)
        `shouldBe` False

    it "y verla dos veces cierra igual, que es lo que la repetición exige" $
      -- El campo de estado emite `Finalised` más de una vez (2026-09-14 (k)). Aquí
      -- la señal se COMPARA contra la hora de arranque y no se consume, así que un segundo
      -- aviso de la misma sesión no adelanta nada. Un «avanza a la siguiente» se
      -- habría saltado una sesión entera.
      feedWindowOpen bakuAfterP1 [bakuP1, bakuP2] (Just bakuP1FinalisedAgain)
        `shouldBe` False

    it "y se reabre sola cuando la siguiente sesión cruza su apertura" $
      -- Sin olvidar la señal ni mover ningún puntero: la hora de arranque de P2 es
      -- posterior a la finalización de P1, y con eso basta.
      feedWindowOpen bakuInLeadP2 [bakuP1, bakuP2] (Just bakuP1Finalised)
        `shouldBe` True

    it "el orden del calendario no decide nada" $
      -- OpenF1 lo sirve ordenado, pero apoyarse en eso sería apoyarse en algo que
      -- nadie promete: lo que manda es la apertura más reciente, no la última fila.
      feedWindowOpen bakuInLeadP2 [bakuP2, bakuP1] (Just bakuP1Finalised)
        `shouldBe` True

    it "la finalización de la sesión anterior, vista con la ventana ya abierta, no la cierra" $
      -- La P1 de Malasia: hasta anunciarla, el feed siguió dando la carrera de Bakú
      -- por finalizada, y esa señal cerró la ventana de la P1 hasta la de la P2.
      -- Ninguna sesión acaba antes de empezar: lo visto antes de su hora es de otra.
      feedWindowOpen malasiaInLeadP1 [malasiaP1] (Just malasiaBakuStillShown)
        `shouldBe` True

    it "y la de la propia sesión, vista después de su hora, sí la cierra" $
      -- El control del caso anterior: una regla que nunca cerrara también lo pasaría.
      feedWindowOpen malasiaAfterP1 [malasiaP1] (Just malasiaP1Finalised)
        `shouldBe` False

    prop "abierta la ventana, solo la cierra una finalización desde la hora de arranque"
      closesOnlyFromStart

    it "la finalizada que dijo el feed cierra; la deducida tras la bandera, no" $
      -- La clasificación Sprint de Singapur: la deducida a los 12 min de la bandera
      -- de SQ1 cerró la ventana, y la SQ2 y la SQ3 no se vieron.
      map closesFeedWindow
          [StateReading SessionFinalised Heard, StateReading SessionFinalised Derived]
        `shouldBe` [True, False]

  -- Lo que `GET /fastf1/live` entrega: la tabla y la sesión en la MISMA foto, así
  -- que hablan del mismo instante. Los fixtures llevan las claves que el
  -- microservicio emite, no una forma inventada.
  describe "FeedLive" $ do
    it "lee las dos mitades de una respuesta completa" $
      fmap (fmap fsState . flSession) (tryLive feedLiveFull)
        `shouldBe` Right (Just "Started")

    it "y sus filas, que son las de siempre" $
      fmap (map frDriver . flRows) (tryLive feedLiveFull)
        `shouldBe` Right ["VER", "LEC"]

    it "la sesión puede ser null, y eso es «el feed no la anunció»" $
      -- No es lo mismo que anunciarla con los campos vacíos: aquello sí llega como
      -- un FeedSession con sus defaults, y esto como la ausencia que es.
      fmap flSession (tryLive feedLiveWithoutSession)
        `shouldBe` Right Nothing

    it "el campo de sesión puede faltar entero, con el mismo significado" $
      fmap flSession (tryLive feedLiveSessionAbsent)
        `shouldBe` Right Nothing

    it "la tabla vacía decodifica: es «no hay sesión rodando», no un fallo" $
      -- Es la señal con la que `Handler.Live.Context` baja a OpenF1, así que
      -- tratarla como error cerraría ese camino.
      fmap flRows (tryLive feedLiveEmpty) `shouldBe` Right []

    it "sin el campo de las filas NO decodifica, que es lo que la manda a la cache" $
      -- La asimetría con la sesión es deliberada: una respuesta sin filas es
      -- legítima, y una sin el campo entero es un contrato roto. Fundirlos haría
      -- que un microservicio averiado se leyera como «no hay sesión».
      isLeft (tryLive feedLiveRowsAbsent) `shouldBe` True

  -- Los valores son los que el microservicio emitió sobre la clasificación de Malasia
  -- reconstruida a las 08:30 UTC, ya en la Q2.
  describe "lo que el feed sabe de una clasificación" $ do
    it "la sesión trae la parte, cuántos entran, el corte y la pista" $
      fmap (\s -> (fsPart s, fsEntries s, fsCutOffTime s, fsTrack s))
           (trySession feedSessionMalaysiaQ2)
        `shouldBe` Right (Just 2, [22, 16, 10], Just "1:43.230", Just (FeedTrack "1" "AllClear"))

    it "y los avisos que no son de bandera, con su hora en UTC y su texto" $
      fmap fsNotices (trySession feedSessionMalaysiaQ2)
        `shouldBe` Right
          [ FeedNotice "2026-10-03T08:22:15" "Other"
              "FIA STEWARDS: Q1 INCIDENT INVOLVING CAR 18 (STR) NOTED - FAILING TO FOLLOW \
              \RACE DIRECTORS INSTRUCTIONS - MAXIMUM DELTA TIME"
          ]

    it "sin nada de eso decodifica igual: fuera de clasificación no existe" $
      -- Una práctica no trae parte, ni entradas, ni corte; y un microservicio viejo
      -- no trae ni los avisos ni la pista. Ninguna de las dos cosas es un fallo.
      fmap (\s -> (fsPart s, fsEntries s, fsCutOffTime s, fsTrack s, fsNotices s))
           (trySession "{}")
        `shouldBe` Right (Nothing, [], Nothing, Nothing, [])

  describe "el topic SessionStatus" $ do
    it "llega aparte del campo de SessionInfo, tal cual" $
      fmap (\s -> (fsState s, fsTopicStatus s))
           (trySession "{\"siState\":\"Started\",\"siTopicStatus\":\"Aborted\"}")
        `shouldBe` Right ("Started", Just "Aborted")

    it "sin él decodifica igual, como un microservicio viejo" $
      fmap fsTopicStatus (trySession "{\"siState\":\"Started\"}")
        `shouldBe` Right Nothing

    it "una fila trae la mejor de cada parte, si está eliminada y si va sin 107 %" $
      -- VER lidera la Q2 sin vuelta en ella: su BestLapTime ya se vació, y la de la
      -- Q1 solo sobrevive en la lista por partes.
      fmap (map (\r -> (frDriver r, frPartBests r, frKnockedOut r, frCutoff r)))
           (tryFeedRows feedRowsMalaysiaQ2)
        `shouldBe` Right
          [ ("VER", ["1:36.477", "-", "-"], False, False)
          , ("PER", ["1:38.933", "-", "-"], True, False)
          , ("ANT", ["-", "-", "-"], False, True)
          ]

    it "la sesión servida lleva la parte, y el 0 de antes de empezar no es una parte" $ do
      fmap (siPart . feedSession raceServedAt) (trySession feedSessionMalaysiaQ2)
        `shouldBe` Right (Just 2)
      fmap (siPart . feedSession raceServedAt) (trySession "{\"siPart\":0}")
        `shouldBe` Right Nothing
      fmap (siPart . feedSession raceServedAt) (trySession "{}")
        `shouldBe` Right Nothing

    it "la tabla servida lleva lo de cada fila: la mejor de cada parte, eliminada y sin 107 %" $
      fmap (map (\r -> (ltDriver r, ltPartBests r, ltKnockedOut r, ltCutoff r)) . feedRows)
           (tryFeedRows feedRowsMalaysiaQ2)
        `shouldBe` Right
          [ ("VER", ["1:36.477", "-", "-"], False, False)
          , ("ANT", ["-", "-", "-"], False, True)
          , ("PER", ["1:38.933", "-", "-"], True, False)
          ]

    it "Best Lap es la menor de todas las partes: el feed vacía la suya en cada parte" $
      -- VER y PER, de la Q2 de Malasia: VER sin vuelta en ella y PER eliminado; ANT
      -- sin ninguna vuelta todavía.
      fmap (map (\r -> (ltDriver r, ltBestLap r)) . feedRows) (tryFeedRows feedRowsMalaysiaQ2)
        `shouldBe` Right [("VER", "1:36.477"), ("ANT", "-"), ("PER", "1:38.933")]

    it "con vuelta en varias partes gana la menor, sea de la parte que sea" $ do
      -- VER y HAD en la Q3 de Malasia (08:52 UTC): VER aún sin vuelta en la Q3, HAD
      -- con la más rápida de la sesión en ella.
      sessionBestLap "-" ["1:36.477", "1:35.696", "-"] `shouldBe` "1:35.696"
      sessionBestLap "1:35.558" ["1:36.898", "1:36.192", "1:35.558"] `shouldBe` "1:35.558"

    it "fuera de clasificación no cambia nada, ni lo que no es un tiempo" $
      map (uncurry sessionBestLap) [("1:29.345", []), ("-", []), ("", [])]
        `shouldBe` ["1:29.345", "-", ""]

    it "y la sesión servida, cuántos entran en cada parte y el 107 %" $
      fmap ((\s -> (siEntries s, siCutOffTime s)) . feedSession raceServedAt)
           (trySession feedSessionMalaysiaQ2)
        `shouldBe` Right ([22, 16, 10], Just "1:43.230")

    it "mientras la página espera, el 107 % no se enseña: diría que alguien ya marcó" $
      siCutOffTime (waitingSession raceSessionFixture {siCutOffTime = Just "1:43.230"})
        `shouldBe` Nothing

    it "sin esos campos la fila es la de siempre: ni eliminada ni fuera del 107 %" $
      fmap (map (\r -> (frPartBests r, frKnockedOut r, frCutoff r)))
           (tryFeedRows feedTableMinimal)
        `shouldBe` Right [([], False, False)]

  describe "parseRemaining y parseFeedInstant" $ do
    it "lee las dos longitudes que una duración puede tener" $
      map parseRemaining ["01:59:59", "02:00:00", "00:00:00", "15:00"]
        `shouldBe` [Just 7199, Just 7200, Just 0, Just 900]

    it "lo que no es una duración entera da Nothing, sin quedarse con la mitad" $
      -- Un reloj a medio leer es peor que ninguno: diría una hora que nadie dio.
      map parseRemaining ["", "1:2:3:4", "01:xx:59", "01:59", "-1:00:00", "1h"]
        `shouldBe` [Nothing, Nothing, Nothing, Just 119, Nothing, Nothing]

    it "lee el instante con cualquier precisión de fracción, y sin ella" $
      -- Medido: siete dígitos en la foto inicial y dos en un delta de la misma
      -- carrera, así que fijar la precisión habría roto con uno de los dos.
      map (fmap (const ()) . parseFeedInstant)
        [ "2026-09-13T12:58:15.4797492Z"
        , "2026-09-13T13:04:05.01Z"
        , "2026-09-13T13:04:05Z"
        ]
        `shouldBe` [Just (), Just (), Just ()]

    it "un instante con otra forma da Nothing" $
      map parseFeedInstant ["", "13:04:05", "2026-09-13 13:04:05"]
        `shouldBe` [Nothing, Nothing, Nothing]

  -- El único caso del cliente del feed que no necesita red: su techo de duración.
  -- Existe porque el número no es una preferencia sino una medición, y bajarlo
  -- rompería el peldaño entero sin que nada más se pusiera rojo.
  describe "feedTimeoutSeconds" $
    it "deja margen sobre lo que cuesta una foto del feed, sin esperar lo imposible" $ do
      -- Medido el 2026-09-12 sin sesión en marcha: 16,87, 17,00 y 16,99 s. Con un
      -- techo por debajo, TODA respuesta buena se leería como fallo del feed, y un
      -- fallo del feed sirve desde la cache sin intentar OpenF1. El margen tiene que
      -- cubrir además el solape de dos clientes, que ya se vio pasarse de 20 s.
      feedTimeoutSeconds `shouldSatisfy` (>= 30)
      -- Por arriba, el propio microservicio se rinde: aplica su plazo de 15 s tres
      -- veces, así que pasados ~45 s contesta 503 y esperar más es esperar algo que
      -- ya no va a llegar.
      feedTimeoutSeconds `shouldSatisfy` (<= 45)

  -- Vive en `common` y no en el widget justamente para poder probarse aquí: el
  -- paquete `frontend` no tiene suite, así que sin esta mudanza la única cobertura
  -- de las etiquetas sería mirar la página.
  describe "statusLabel" $ do
    it "da la sigla de las tres marcas" $
      map statusLabel [Dnf, Dns, Dsq] `shouldBe` ["DNF", "DNS", "DSQ"]

    it "deja en blanco al piloto sin incidencia, y no la raya de `noData`" $
      -- La raya significa «nadie dio esta cifra»; aquí el estado __se sabe__ y es
      -- que no hay nada que señalar. En blanco, para que las tres marcas destaquen
      -- en una columna de 22 filas.
      statusLabel Running `shouldBe` ""

    it "no repite etiqueta entre estados distintos" $
      -- Dos estados con la misma sigla serían indistinguibles en la tabla, que es
      -- el defecto que este módulo existe para cerrar.
      let labels = map statusLabel [Running, Dnf, Dns, Dsq]
       in length (nub labels) `shouldBe` length labels

  describe "sessionTitle" $ do
    it "junta el gran premio y el nombre, y deja fuera el tipo" $
      -- El tipo repetiría la palabra: medido sobre el calendario de 2026, tipo y
      -- nombre coinciden en 50 de las 131 sesiones, y son justo la carrera y la
      -- clasificación.
      sessionTitle (namedSession "Race" "Race" "Spanish Grand Prix")
        `shouldBe` "Spanish Grand Prix · Race"

    it "el nombre distingue las formas que el tipo confunde" $
      -- `Sprint` llega con tipo `Race` y `Sprint Qualifying` con tipo
      -- `Qualifying`, que son los mismos que la carrera y la clasificación
      -- largas: con el tipo dentro, los cuatro modos no se distinguirían.
      map sessionTitle
          [ namedSession "Race"       "Sprint"            "Azerbaijan Grand Prix"
          , namedSession "Qualifying" "Sprint Qualifying" "Azerbaijan Grand Prix"
          , namedSession "Practice"   "Practice 1"        "Azerbaijan Grand Prix"
          ]
        `shouldBe` [ "Azerbaijan Grand Prix · Sprint"
                   , "Azerbaijan Grand Prix · Sprint Qualifying"
                   , "Azerbaijan Grand Prix · Practice 1"
                   ]

    it "sin gran premio no queda un separador suelto" $
      -- OpenF1 sirve la sesión con el gran premio en blanco cuando no lo sabe
      -- (`openf1Session`), y entonces el título es el nombre a secas.
      sessionTitle (namedSession "Race" "Race" "") `shouldBe` "Race"

    it "el circuito va entre el gran premio y el nombre" $
      sessionTitle raceSessionFixture `shouldBe` "Spanish Grand Prix · Madring · Race"

    it "sin gran premio el circuito abre el título, sin separador suelto" $
      sessionTitle raceSessionFixture {siMeeting = ""} `shouldBe` "Madring · Race"

    it "un circuito vacío se salta igual que uno ausente" $
      -- El microservicio no emite la clave vacía, pero OpenF1 podría mandar la
      -- cadena: los dos casos tienen que dar el mismo título.
      map sessionTitle
          [ raceSessionFixture {siCircuit = Just ""}
          , raceSessionFixture {siCircuit = Nothing}
          ]
        `shouldBe` ["Spanish Grand Prix · Race", "Spanish Grand Prix · Race"]

    it "la parte de una clasificación va al final, con SQ en la clasificación Sprint" $
      map sessionTitle
          [ (namedSession "Qualifying" "Qualifying"        "Singapore Grand Prix") {siPart = Just 2}
          , (namedSession "Qualifying" "Sprint Qualifying" "Singapore Grand Prix") {siPart = Just 2}
          , (namedSession "Qualifying" "Qualifying"        "Singapore Grand Prix") {siPart = Nothing}
          ]
        `shouldBe` [ "Singapore Grand Prix · Qualifying · Q2"
                   , "Singapore Grand Prix · Sprint Qualifying · SQ2"
                   , "Singapore Grand Prix · Qualifying"
                   ]

  describe "formatCountdown" $ do
    it "da las tres unidades mayores y no la cuarta" $
      -- A seis días los segundos son ruido; a cuatro minutos ya no hay días y los
      -- segundos entran solos.
      map formatCountdown
          [ 6 * 86400 + 19 * 3600 + 25 * 60 + 10
          , 2 * 3600 + 30 * 60 + 15
          , 4 * 60 + 50
          , 50
          ]
        `shouldBe` ["6 d 19 h 25 min", "2 h 30 min 15 s", "4 min 50 s", "50 s"]

    it "se salta las magnitudes en cero y las tres siguen siendo tres" $
      -- Los dos casos del 2026-09-17: un cero en medio gasta sitio
      -- y una de las tres posiciones para decir que no hay nada que decir.
      map formatCountdown
          [ 3 * 86400 + 50 * 60 + 36
          , 12 * 86400 + 30 * 60
          ]
        `shouldBe` ["3 d 50 min 36 s", "12 d 30 min"]

    it "las tres pueden no ser contiguas, y se acepta a sabiendas" $
      -- El precio de la regla de arriba. Sale de saltarse dos magnitudes seguidas.
      formatCountdown (86400 + 1) `shouldBe` "1 d 1 s"

    it "recorta también las de cola que valen cero" $
      formatCountdown (6 * 86400) `shouldBe` "6 d"

    it "el cero se dice, no se calla" $
      -- En blanco se leería como que la cuenta atrás se rompió.
      formatCountdown 0 `shouldBe` "0 s"

    it "lo negativo es cero" $
      -- Mismo criterio que `formatClock`: no hay forma de decir «falta menos que
      -- nada», y el productor de hoy ya no baja de cero, pero eso es invariante suyo.
      formatCountdown (negate 500) `shouldBe` "0 s"

    it "cruza el día sin envolverse a 24 h" $
      -- 48 h son dos días, no cero. Es el equivalente de lo que `formatClock`
      -- promete al no envolver sus horas.
      formatCountdown (2 * 86400) `shouldBe` "2 d"

  describe "upNextLabel y tickDown" $ do
    it "la que rueda calla, y la que no se sabe lo dice" $
      -- Los dos silencios son distintos: uno es a propósito y el otro es el arranque
      -- del proceso. En blanco los dos, no se distinguirían.
      map (upNextLabel 0) [NextSilent, NextUnknown] `shouldBe` ["", "Próxima: …"]

    it "la que aún no empieza no se nombra: ya está escrita al lado" $
      upNextLabel 0 (NextStartsIn (12 * 60)) `shouldBe` "empieza en 12 min"

    it "y la siguiente sí, con su etiqueta delante" $
      upNextLabel 0 (NextAfter "Azerbaijan Grand Prix" (6 * 86400 + 19 * 3600))
        `shouldBe` "Azerbaijan Grand Prix · en 6 d 19 h"

    it "con la cuenta en 0 dice que arranca, también la siguiente; un segundo antes, todavía cuenta" $ do
      upNextLabel 0 (NextStartsIn 0) `shouldBe` "arrancando…"
      upNextLabel 0 (NextAfter "Qualifying" 0) `shouldBe` "Qualifying · arrancando…"
      upNextLabel 0 (NextStartsIn 1) `shouldBe` "empieza en 1 s"
      upNextLabel 0 (NextAfter "Qualifying" 1) `shouldBe` "Qualifying · en 1 s"

    it "el tic descuenta un segundo de las dos que cuentan" $
      map tickDown [NextStartsIn 100, NextAfter "Baku" 100]
        `shouldBe` [NextStartsIn 99, NextAfter "Baku" 99]

    it "y no toca a las dos que no cuentan" $
      map tickDown [NextSilent, NextUnknown] `shouldBe` [NextSilent, NextUnknown]

    it "no baja de cero por mucho que se tique" $
      -- La respuesta siguiente dice qué hay después de que la cuenta se agote; esta
      -- función no lo inventa.
      iterate tickDown (NextStartsIn 2) !! 5 `shouldBe` NextStartsIn 0

    it "lo que llegó hace k segundos se pone a la hora del calendario" $
      map (catchUp 41) [NextStartsIn 100, NextAfter "Baku" 100]
        `shouldBe` [NextStartsIn 59, NextAfter "Baku" 59]

    it "ponerse al día no toca a las que no cuentan, no sube con k negativo ni baja de cero" $ do
      map (catchUp 41) [NextSilent, NextUnknown] `shouldBe` [NextSilent, NextUnknown]
      catchUp (-5) (NextStartsIn 10) `shouldBe` NextStartsIn 10
      catchUp 41 (NextAfter "Baku" 30) `shouldBe` NextAfter "Baku" 0

    prop "ponerse al día en dos saltos es ponerse al día en uno" $
      \(NonNegative a) (NonNegative b) (NonNegative n) ->
        catchUp a (catchUp b (NextStartsIn n)) === catchUp (a + b) (NextStartsIn n)

  describe "shownNext" $ do
    it "sin tabla todavía no se sabe, que es con lo que arranca la cuenta" $
      shownNext Nothing `shouldBe` NextUnknown

    it "la primera tabla que pide callar es un cambio y no se pierde" $
      -- Abrir con la sesión rodando: si antes de la primera respuesta ya valiera
      -- callar, la cuenta no vería el cambio y se quedaría en «Próxima: …».
      shownNext (Just liveTableFixture {liveNext = NextSilent}) `shouldBe` NextSilent

  describe "sessionStateWord y bandMark" $ do
    it "da la palabra de los tres estados publicados" $
      map sessionStateWord [SessionInactive, SessionStarted, SessionFinalised]
        `shouldBe` ["Por empezar", "En marcha", "Finalizada"]

    it "lo que no se reconoce sale crudo, con el texto que la fuente mandó" $
      -- Es para lo que `SessionUnknown` guarda el texto: traducirlo sería inventar
      -- una palabra para algo que aún no sabemos qué es. Y el texto NO se
      -- normaliza, así que llega con las mayúsculas que trajo.
      map sessionStateWord [SessionUnknown "Aborted", SessionUnknown ""]
        `shouldBe` ["Aborted", ""]

    it "no repite palabra entre estados distintos" $
      -- Mismo criterio que `statusLabel`: dos estados con la misma palabra serían
      -- indistinguibles en la banda.
      let words' = map sessionStateWord
                     [ SessionInactive, SessionStarted, SessionChequered
                     , SessionRedFlag, SessionFinalised ]
       in length (nub words') `shouldBe` length words'

    it "el asterisco sale solo en lo deducido" $
      map (bandMark False . Just)
          [ StateReading SessionFinalised Heard
          , StateReading SessionFinalised Derived
          ]
        `shouldBe` ["", "*"]

    it "lo desconocido no lleva marca: llegó de la fuente, así que es oído" $
      -- El cuarto caso del estado y la marca de procedencia son preguntas
      -- distintas. Un valor raro sigue siendo lo que el feed dijo.
      bandMark False (Just (StateReading (SessionUnknown "Aborted") Heard))
        `shouldBe` ""

    it "los dos asteriscos de lo conservado mandan sobre el uno de lo deducido" $
      -- No se suman: tres asteriscos no significan nada, y de las dos cosas la que
      -- decide si el dato es de ahora es que sea conservado.
      map (`bandMark` Just (StateReading SessionFinalised Derived))
          [False, True]
        `shouldBe` ["*", "**"]

    it "una sesión conservada sin estado deja los dos asteriscos solos" $
      -- Es lo que le da ancla al aviso: sin ellos, el caso que esto arregla sería
      -- el único que no se avisa.
      (bandPieces Nothing Nothing Nothing, bandMark True Nothing) `shouldBe` ([], "**")

    it "sin estado y sin conservar no hay nada que leer" $
      (bandPieces Nothing Nothing Nothing, bandMark False Nothing) `shouldBe` ([], "")

  -- Lo que tiene símbolo va dibujado y lo demás, con palabra (decidido el
  -- 2026-10-05).
  describe "bandPieces" $ do
    it "la bandera a cuadros y la roja se dibujan; los demás estados se nombran" $
      map (\s -> bandPieces (Just s) Nothing Nothing)
          [SessionChequered, SessionRedFlag, SessionStarted, SessionFinalised]
        `shouldBe`
          [ [PieceFlag ChequeredFlag], [PieceFlag RedFlag]
          , [PieceWord "En marcha"], [PieceWord "Finalizada"] ]

    it "la pista va detrás del estado, dibujada o nombrada" $
      map (\t -> bandPieces (Just SessionStarted) (Just t) Nothing)
          [TrackYellow, TrackRed, TrackSafetyCar, TrackVsc, TrackVscEnding]
        `shouldBe`
          [ [PieceWord "En marcha", PieceFlag YellowFlag]
          , [PieceWord "En marcha", PieceFlag RedFlag]
          , [PieceWord "En marcha", PieceWord "Safety Car"]
          , [PieceWord "En marcha", PieceWord "VSC"]
          , [PieceWord "En marcha", PieceWord "VSC termina"]
          ]

    it "con la sesión por empezar también: la roja de la salida suspendida de Malasia" $
      bandPieces (Just SessionInactive) (Just TrackRed) Nothing
        `shouldBe` [PieceWord "Por empezar", PieceFlag RedFlag]

    it "con la bandera, la roja o la sesión acabada, la pista no se enseña" $
      -- La amarilla de la sesión anterior viaja en la foto hasta el anuncio de la
      -- siguiente; y con la roja de control de carrera la pista también dice roja.
      map (\s -> bandPieces (Just s) (Just TrackYellow) Nothing)
          [SessionChequered, SessionRedFlag, SessionFinalised]
        `shouldBe`
          [[PieceFlag ChequeredFlag], [PieceFlag RedFlag], [PieceWord "Finalizada"]]

    it "los huecos: la palabra o la bandera de cada pieza, y el separador solo entre dos" $ do
      let two = bandPieces (Just SessionStarted) (Just TrackYellow) Nothing
      (pieceWord (listToMaybe two), pieceFlag (listToMaybe (drop 1 two)), pieceSeparator two)
        `shouldBe` ("En marcha", Just YellowFlag, " · ")
      pieceSeparator (bandPieces (Just SessionStarted) Nothing Nothing) `shouldBe` ""
      (pieceWord Nothing, pieceFlag Nothing) `shouldBe` ("", Nothing)

    it "cada bandera se nombra al pasar el ratón" $
      map flagName [YellowFlag, RedFlag, ChequeredFlag]
        `shouldBe` ["Bandera amarilla", "Bandera roja", "Bandera a cuadros"]

    it "la marca es lo ÚNICO que distingue un estado oído de uno deducido" $
      -- El control negativo de la afirmación de arriba: sin `srBasis` los dos
      -- valores serían iguales, y es justo la propiedad que se perdería en
      -- silencio al repetir sesiones pasadas.
      StateReading SessionFinalised Heard
        `shouldNotBe` StateReading SessionFinalised Derived

  -- Lo que las marcas no caben en decir. Con dos asteriscos el de lo deducido deja
  -- de verse, así que este texto es el único sitio donde esa segunda mitad puede
  -- decirse, y de ahí que se componga en vez de elegir.
  describe "bandNote" $ do
    it "sin nada que aclarar es la cadena vacía, que es lo que deja el botón inerte" $
      bandNote Nothing False `shouldBe` ""

    it "de lo conservado dice de cuándo es, y nada más" $
      bandNote (Just 12) False `shouldBe` "Sesión de hace 12 s"

    it "de lo deducido dice de dónde salió el estado" $
      bandNote Nothing True `shouldBe` "Estado previsto por el calendario"

    it "cuando concurren, las dos frases y en ese orden" $
      -- La edad va delante porque es la que cambia: leerla al final obligaría a
      -- recorrer una frase fija cada segundo para ver el número.
      bandNote (Just 12) True
        `shouldBe` "Sesión de hace 12 s. Estado previsto por el calendario"

    it "un corte largo se lee en minutos, sin decidirlo aquí" $
      -- Sale de `formatCountdown`, el mismo que la cuenta atrás: un segundo formato
      -- para el mismo hecho divergiría del otro.
      bandNote (Just 95) False `shouldBe` "Sesión de hace 1 min 35 s"

    it "el cero se dice y no se calla" $
      -- Callar se leería como que el aviso se rompió, que es el mismo criterio con
      -- el que `formatCountdown` decide no devolver blanco.
      bandNote (Just 0) False `shouldBe` "Sesión de hace 0 s"

  -- La coherencia entre los dos respaldos de FastF1. No es cosmética: los dos
  -- widgets se miran a la vez, así que un coche que el de comparación pinta y el
  -- selector no lista sería una contradicción visible con el servicio apagado.
  describe "los dummies de Drivers y Comparison" $ do
    it "la parrilla de respaldo contiene los coches que la comparación de respaldo pinta" $ do
      let numbers = map deNumber Drivers.dummy
      map ceCar (lcEntries Comparison.dummy) `shouldSatisfy` all (`elem` numbers)

    it "y les da el mismo acrónimo que la parrilla, no uno distinto para el mismo coche" $ do
      -- La mitad que faltaba, y la que se había desincronizado: el dummy de
      -- comparación decía que el coche 1 era VER desde la Fase 1, y la primera
      -- parrilla real (2026-08-06) mostró que es NOR. Contener el número no basta
      -- si las dos áreas lo nombran distinto.
      [codeOfCar (ceCar e) | e <- lcEntries Comparison.dummy]
        `shouldBe` [Just (ceDriver e) | e <- lcEntries Comparison.dummy]

    it "los coches de la comparación de respaldo son los del defecto, en su orden" $
      T.intercalate "," (map ceCar (lcEntries Comparison.dummy)) `shouldBe` Comparison.defaultDrivers

    it "los sectores de la comparación de respaldo suman sus tiempos de vuelta" $
      -- Lo que el dummy anterior incumplía: NOR más rápido en la cabecera y «por
      -- detrás» en la curva. Con la Δ calculada desde los sectores, la cabecera y la
      -- curva solo cuadran si los sectores suman la vuelta.
      let near a b = abs (a - b) < 1e-9
       in [fmap (\(a, b, c) -> a + b + c) (ceSectors e) | e <- lcEntries Comparison.dummy]
            `shouldSatisfy` and . zipWith near [89.512, 89.345] . map (fromMaybe 0)

  -- Lógica del __widget__, probada aquí porque `frontend` no tiene suite
  -- (2026-08-04). Es lo único que impide que un acrónimo
  -- tecleado salga hacia un endpoint que responde 200 con el dummy.
  describe "driversParam" $ do
    it "une dos números de coche en el valor que espera el query" $
      driversParam "1" "16" `shouldBe` Just "1,16"

    it "recorta los espacios, que son descuido de tecleo y no intención" $
      driversParam "  1 " "16  " `shouldBe` Just "1,16"

    it "rechaza el acrónimo, que es el fallo silencioso que esta función existe para cerrar" $ do
      driversParam "VER" "LEC" `shouldBe` Nothing
      driversParam "1" "LEC" `shouldBe` Nothing

    it "rechaza el campo vacío o en blanco en cualquiera de los dos lados" $ do
      driversParam "" "16" `shouldBe` Nothing
      driversParam "1" "   " `shouldBe` Nothing

    it "acepta un coche contra sí mismo: es legal en la API y da el delta plano" $
      driversParam "1" "1" `shouldBe` Just "1,1"

    -- El `Just` intermedio no es ruido: `comparisonPathFor` ya acepta `Maybe`, y
    -- pasarle el `Nothing` de una entrada inválida daría el path __sin__ query —
    -- es decir, la comparación por defecto presentada como la que se pidió. El
    -- widget tiene que quedarse en el `Maybe` de fuera y no disparar nada.
    it "compone con comparisonPathFor, que es su único uso" $
      fmap (\d -> comparisonPathFor Nothing (Just d) 0) (driversParam "44" "63")
        `shouldBe` Just "/api/comparison?drivers=44,63"

    it "una lista de 1 a 5 números, la referencia primero; otra cantidad o un acrónimo, nada" $ do
      driversListParam ["16", " 1", "3 ", "63", "81"] `shouldBe` Just "16,1,3,63,81"
      driversListParam ["16"] `shouldBe` Just "16"
      driverCodesParam ["LEC", "VER"] `shouldBe` Just "LEC,VER"
      driverCodesParam [] `shouldBe` Nothing
      driverCodesParam ["LEC", "16"] `shouldBe` Nothing
      driverCodesParam ["lec"] `shouldBe` Nothing
      driversListParam [] `shouldBe` Nothing
      driversListParam ["16", "1", "3", "63", "81", "44"] `shouldBe` Nothing
      driversListParam ["16", "NOR"] `shouldBe` Nothing

    prop "con dos coches, lo mismo que driversParam" $
      let raw = elements ["1", "16", " 63 ", "NOR", "", "  "]
       in forAll ((,) <$> raw <*> raw) $ \(a, b) ->
            driversListParam [a, b] === driversParam a b

    it "las muestras van en el query solo si son positivas" $ do
      comparisonPathFor Nothing (Just "16,1") 100 `shouldBe` "/api/comparison?drivers=16,1&samples=100"
      comparisonPathFor Nothing Nothing 0 `shouldBe` "/api/comparison"
      comparisonPathFor (Just "2026-13-Q") Nothing (-5) `shouldBe` "/api/comparison?session=2026-13-Q"

  -- El escalado del gráfico vive en `common` y no en `Widgets.Comparison`
  -- justamente para llegar hasta aquí: el paquete `frontend` no tiene suite
  -- (2026-08-04). Los dos primeros casos son las dos
  -- divisiones por cero reales del módulo.
  describe "Common.Chart" $ do
    it "la serie vacía no produce puntos ni atributo, en vez de dividir por cero" $ do
      deltaPoints [] `shouldBe` []
      deltaPolyline [] `shouldBe` ""

    it "una serie constante no degenera el rango (una vuelta contra sí misma)" $ do
      deltaRange [0, 0, 0] `shouldBe` (-1, 1)
      map snd (deltaPoints [0, 0, 0]) `shouldBe` replicate 3 (chartHeight / 2)

    it "el eje incluye el cero aunque la serie no lo cruce" $ do
      deltaRange [0.1, 0.2, 0.3] `shouldBe` (0, 0.3)
      deltaRange [-0.3, -0.2, -0.1] `shouldBe` (-0.3, 0)

    it "la línea del cero se apoya en el borde cuando la serie no cambia de signo" $ do
      zeroLineY [0.1, 0.2, 0.3] `shouldBe` chartHeight - chartPad
      zeroLineY [-0.3, -0.2, -0.1] `shouldBe` chartPad

    it "un solo punto va al centro horizontal y no divide por cero" $
      map fst (deltaPoints [0.5]) `shouldBe` [chartWidth / 2]

    it "la serie del dummy ocupa el ancho útil de extremo a extremo" $
      -- Se casa la lista entera en vez de pedirle el primero y el último: cuatro
      -- entradas dan cuatro puntos, y así la aridad queda afirmada junto a los
      -- extremos en lugar de darse por supuesta.
      case map fst (deltaPoints [0.0, -0.048, 0.081, 0.167]) of
        [x0, _, _, x3] -> (x0, x3) `shouldBe` (chartPad, chartWidth - chartPad)
        other          -> expectationFailure ("se esperaban cuatro puntos: " <> show other)

    it "emite `points` con coordenadas enteras, sin notación científica" $
      deltaPolyline [0, 0, 0] `shouldBe` "10,100 300,100 590,100"

    prop "ninguna coordenada se sale del viewBox" (staysInsideViewBox deltaPoints)

  -- La fila de debajo del gráfico de Lap Comparison: nombre y valor de cada frontera,
  -- con los números tal como llegan del microservicio.
  describe "frontierCells" $ do
    let series = [0, -0.13400000000000034, 0.19299999999999784, 0.6170000000000044]
    it "cuatro fronteras: su nombre y su valor con signo y unidad" $
      map (\(_, name, value) -> (name, value)) (frontierCells series)
        `shouldBe`
          [ ("Inicio", "0.000 s")
          , ("S1", "\x2212\&0.134 s")
          , ("S2", "+0.193 s")
          , ("S3", "+0.617 s")
          ]

    it "cada valor va en la X de su punto" $
      map (\(x, _, _) -> x) (frontierCells series)
        `shouldBe` map ((\x -> x / chartWidth * 100) . fst) (deltaPoints series)

    it "con otro número de valores no se nombra nada" $ do
      frontierCells [] `shouldBe` []
      frontierCells [0, 0.1, 0.2] `shouldBe` []

  -- El eje de Lap Comparison: múltiplos de un paso redondo, hasta siete, con cada
  -- extremo alargado al múltiplo más lejano del cero cuando le queda igual o más cerca.
  describe "axisTicks" $ do
    let series = [0, -0.13400000000000034, 0.19299999999999784, 0.6170000000000044]
        labels = map (\(_, _, label) -> label) . axisTicks
    it "NOR contra LEC: paso de 0.2, y el −0.134 alarga el eje hasta −0.200" $
      labels series
        `shouldBe` ["+0.600 s", "+0.400 s", "+0.200 s", "0.000 s", "\x2212\&0.200 s"]

    it "de 0 a 1, seis marcas de 0.2" $
      labels [0, 0.3, 0.6, 1.0]
        `shouldBe` ["+1.000 s", "+0.800 s", "+0.600 s", "+0.400 s", "+0.200 s", "0.000 s"]

    it "a medio paso exacto, el extremo también alarga" $
      labels [0, -0.1, 0.6, 1.0]
        `shouldBe` [ "+1.000 s", "+0.800 s", "+0.600 s", "+0.400 s", "+0.200 s"
                   , "0.000 s", "\x2212\&0.200 s" ]

    it "el alargamiento puede dejar ocho marcas" $ do
      labels [0, 0.3, 0.5, 0.68]
        `shouldBe` [ "+0.700 s", "+0.600 s", "+0.500 s", "+0.400 s", "+0.300 s"
                   , "+0.200 s", "+0.100 s", "0.000 s" ]
      labels [-0.18, 0.1, 0.3, 0.48]
        `shouldBe` [ "+0.500 s", "+0.400 s", "+0.300 s", "+0.200 s", "+0.100 s"
                   , "0.000 s", "\x2212\&0.100 s", "\x2212\&0.200 s" ]

    it "si dejaría nueve, sube el paso" $
      labels [-0.18, 0.1, 0.3, 0.58]
        `shouldBe` ["+0.600 s", "+0.400 s", "+0.200 s", "0.000 s", "\x2212\&0.200 s"]

    it "una diferencia de milésimas baja hasta el paso de 0.001, y no más" $ do
      labels [0, 0.001, 0.002, 0.001] `shouldBe` ["+0.002 s", "+0.001 s", "0.000 s"]
      labels [0, 0.0001, 0.0002, 0.0001] `shouldBe` ["0.000 s"]

    it "toda en cero, solo el cero; vacía, nada" $ do
      labels [0, 0, 0, 0] `shouldBe` ["0.000 s"]
      axisTicks [] `shouldBe` []

    it "el rango del eje alarga solo el extremo que lo pide" $
      axisRange series `shouldBe` (-0.2, snd (deltaRange series))

    it "sin nada que alargar, la marca del cero va en la línea del cero" $ do
      let flat = [0, 0.3, 0.6, 1.0]
      axisRange flat `shouldBe` deltaRange flat
      [y | (v, y, _) <- axisTicks flat, v == 0] `shouldBe` [zeroLineY flat]

    it "la curva del eje pone su cero en la marca del cero" $
      [y | (v, y, _) <- axisTicks series, v == 0] `shouldBe` [axisZeroY series]

    it "con el eje, el −0.134 de NOR contra LEC queda por encima del −0.200 del fondo" $
      map snd (axisPoints series) `shouldSatisfy` all (< chartHeight - chartPad)

    it "sin nada que alargar, la curva del eje es la de siempre; vacía, sin puntos" $ do
      let flat = [0, 0.3, 0.6, 1.0]
      axisPolyline flat `shouldBe` deltaPolyline flat
      axisPolyline [] `shouldBe` ""

    prop "como mucho ocho marcas, y el cero entre ellas" fewTicksWithZero
    prop "de arriba abajo, dentro del lienzo y sin dos etiquetas iguales" ticksReadable
    prop "el rango del eje contiene al de la curva" axisRangeContainsDelta
    prop "la curva del eje no se sale del viewBox" (staysInsideViewBox axisPoints)
    prop "con una sola serie, una de varias es la curva del eje" $ \xs ->
      axisPointsAmong [xs] xs === axisPoints xs
    prop "una de varias no se sale del viewBox aunque otra llegue más lejos"
      (staysInsideViewBox (\xs -> axisPointsAmong [map (* 3) xs, xs] xs))

    it "con varias, la más corta se escala con el rango de todas: no llega al fondo" $ do
      let near = [0, -0.1, -0.2, -0.3]
          far  = [0, -0.4, -0.9, -0.8]
      map snd (axisPointsAmong [near, far] near) `shouldSatisfy` all (< chartHeight / 2)
      axisPointsAmong [near, far] far `shouldBe` axisPoints far

  -- Los sectores son los de la clasificación de Bakú 2026 (FastF1 3.8.3), con LEC de
  -- referencia; los valores esperados salen de GHC.
  describe "Common.Comparison" $ do
    let near a b = abs (a - b) < 1e-9
        nearRows xs ys =
          length xs == length ys && and (zipWith (\x y -> length x == length y && and (zipWith near x y)) xs ys)
        lec = (36.079, 42.073, 25.211)
        nor = (36.279, 41.840, 25.553)
        rus = (36.009, 41.659, 24.858)
    it "contra la referencia: comparado − referencia en Inicio, S1, S2 y S3" $
      deltasAgainst AgainstReference [Just lec, Just nor, Just rus]
        `shouldSatisfy` nearRows [[0, 0, 0, 0], [0, 0.2, -0.033, 0.309], [0, -0.07, -0.484, -0.837]]

    it "contra el más rápido: la base es RUS, aunque no sea la referencia" $
      deltasAgainst AgainstFastest [Just lec, Just nor, Just rus]
        `shouldSatisfy` nearRows [[0, 0.07, 0.484, 0.837], [0, 0.27, 0.451, 1.146], [0, 0, 0, 0]]

    it "sin sus tres sectores no hay Δ: el piloto da [], y sin base, todos" $ do
      deltasAgainst AgainstReference [Just lec, Nothing, Just rus]
        `shouldSatisfy` nearRows [[0, 0, 0, 0], [], [0, -0.07, -0.484, -0.837]]
      deltasAgainst AgainstReference [Nothing, Just nor] `shouldBe` [[], []]
      deltasAgainst AgainstFastest [Nothing, Just nor, Nothing] `shouldBe` [[], [0, 0, 0, 0], []]
      deltasAgainst AgainstFastest [] `shouldBe` []

    it "un empate en el más rápido se lo queda el primero" $
      deltasAgainst AgainstFastest [Just (30, 40, 30), Just (35, 35, 30)]
        `shouldBe` [[0, 0, 0, 0], [0, 5, 0, 0]]

    prop "la última Δ es la diferencia de vueltas, y la de la base es cero" lastDeltaIsLapDiff
    prop "contra el más rápido nadie acaba por debajo del cero" noneEndsBelowFastest

    it "Sectores: las fronteras del coche caen en las de la referencia; 0 y 1 no se mueven" $
      map (anchored (0.3, 0.7) (0.25, 0.6)) [0, 0.3, 0.5, 0.7, 1]
        `shouldSatisfy` (and . zipWith near [0, 0.25, 0.425, 0.6, 1])

    it "Sectores: con las fronteras de la referencia no cambia, ni con unas imposibles" $ do
      all (\f -> near (anchored (0.3, 0.7) (0.3, 0.7) f) f) [0, 0.01 .. 1] `shouldBe` True
      map (anchored (0, 0.7) (0.25, 0.6)) [0.2, 0.9] `shouldBe` [0.2, 0.9]
      anchored (0.7, 0.3) (0.25, 0.6) 0.2 `shouldBe` 0.2

    it "los ejes, en el orden y con el nombre del desplegable; abre en Tiempo" $ do
      map axisLabel axesInOrder `shouldBe` ["Distancia", "Fracción de vuelta", "Tiempo", "Sectores"]
      defaultAxis `shouldBe` AxisTime
      map axisNotice axesInOrder `shouldSatisfy` all (not . T.null)

    it "cada eje lleva las muestras (segundos, metros) a su X" $ do
      let car = LapGeometry 1000 (300, 700)
          ref = LapGeometry 2000 (500, 1200)
          pts = [(0, 0), (10, 300), (20, 500), (30, 700), (40, 1000)]
      axisXs AxisTime car ref pts `shouldBe` [0, 10, 20, 30, 40]
      axisXs AxisDistance car ref pts `shouldBe` [0, 300, 500, 700, 1000]
      axisXs AxisFraction car ref pts `shouldSatisfy` (and . zipWith near [0, 0.3, 0.5, 0.7, 1])
      axisXs AxisSectors car ref pts `shouldSatisfy` (and . zipWith near [0, 0.25, 0.425, 0.6, 1])

    it "Sectores contra sí mismo es la fracción, y sin distancia todo cae a 0" $ do
      let car = LapGeometry 1000 (300, 700)
          pts = [(0, 0), (10, 300), (20, 500), (30, 700), (40, 1000)]
      and (zipWith near (axisXs AxisSectors car car pts) (axisXs AxisFraction car car pts)) `shouldBe` True
      axisXs AxisSectors (LapGeometry 0 (0, 0)) car pts `shouldBe` [0, 0, 0, 0, 0]

    it "Sectores: no desordena la vuelta" $
      and [ anchored (0.3, 0.7) (0.25, 0.6) f <= anchored (0.3, 0.7) (0.25, 0.6) g
          | f <- [0, 0.01 .. 1], g <- [0, 0.01 .. 1], f <= g ]
        `shouldBe` True

  -- El par que pinta hoy la tarjeta, sobre el dummy (LEC referencia, 1:29.512; NOR
  -- comparado y más rápido, 1:29.345) y sus variantes sin vuelta (Monza: el 16 no
  -- tiene vuelta). Los valores, de GHC.
  describe "Common.Comparison: el par" $ do
    let near a b = abs (a - b) < 1e-9
        nearAll xs ys = length xs == length ys && and (zipWith near xs ys)
        (lec, nor) = case lcEntries Comparison.dummy of
          [a, b] -> (a, b)
          _      -> error "el dummy de la comparación ya no son dos coches"
        pair es = Comparison.dummy { lcEntries = es }
        noLap e = e { ceLap = "", ceSectors = Nothing }
        roles b c = fmap (\p -> (ceDriver (pairBase p), ceDriver (pairOther p))) (pairWith b c)
        delta b c = maybe [] pairDelta (pairWith b c)
    it "contra la referencia: la base es la referencia y la Δ, la del otro" $ do
      roles AgainstReference Comparison.dummy `shouldBe` Just ("LEC", "NOR")
      delta AgainstReference Comparison.dummy `shouldSatisfy` nearAll [0.0, 0.048, -0.081, -0.167]

    it "contra el más rápido: si es el otro, pasa a ser la base y se pinta la referencia" $ do
      roles AgainstFastest Comparison.dummy `shouldBe` Just ("NOR", "LEC")
      delta AgainstFastest Comparison.dummy `shouldSatisfy` nearAll [0.0, -0.048, 0.081, 0.167]

    it "contra el más rápido, si lo es la referencia, igual que contra la referencia" $
      map (\b -> roles b (pair [nor, lec])) baselinesInOrder `shouldBe` replicate 2 (Just ("NOR", "LEC"))

    it "sin vuelta: no hay Δ, y la base es la que la tiene si va contra el más rápido" $ do
      roles AgainstReference (pair [noLap lec, nor]) `shouldBe` Just ("LEC", "NOR")
      delta AgainstReference (pair [noLap lec, nor]) `shouldBe` []
      roles AgainstFastest (pair [noLap lec, nor]) `shouldBe` Just ("NOR", "LEC")
      delta AgainstFastest (pair [noLap lec, nor]) `shouldBe` []
      map (\b -> roles b (pair [lec, noLap nor])) baselinesInOrder `shouldBe` replicate 2 (Just ("LEC", "NOR"))
      map (\b -> delta b (pair [lec, noLap nor])) baselinesInOrder `shouldBe` [[], []]

    it "sin dos coches no hay par" $
      pairWith AgainstReference (pair [lec]) `shouldBe` Nothing

    it "de 3 a 5 coches: los tenues primero, después la base y al final el del frente (l)" $ do
      let car d s = lec { ceDriver = d, ceCar = d, ceSectors = Just s }
          pia = car "PIA" (29.1, 31.1, 29.6)
          ver = car "VER" (28.9, 30.9, 29.4)
          five = pair [lec, nor, pia, ver]
          lay b f c = map (\cv -> (ceDriver (cvEntry cv), cvLayer cv)) (curvesOf b f c)
      lay AgainstReference Nothing five `shouldBe` [("PIA", Faint), ("VER", Faint), ("LEC", Behind), ("NOR", Front)]
      lay AgainstReference (Just "VER") five `shouldBe` [("NOR", Faint), ("PIA", Faint), ("LEC", Behind), ("VER", Front)]
      lay AgainstReference (Just "LEC") five `shouldBe` [("PIA", Faint), ("VER", Faint), ("LEC", Behind), ("NOR", Front)]
      lay AgainstFastest Nothing five `shouldBe` [("NOR", Faint), ("PIA", Faint), ("VER", Behind), ("LEC", Front)]
      lay AgainstReference Nothing Comparison.dummy `shouldBe` [("LEC", Behind), ("NOR", Front)]
      lay AgainstReference Nothing (pair [lec]) `shouldBe` [("LEC", Behind)]
      curvesOf AgainstReference Nothing (pair []) `shouldBe` []
      map cvDelta (filter ((== Front) . cvLayer) (curvesOf AgainstReference (Just "VER") five))
        `shouldSatisfy` (\ds -> case ds of
                                  [d] -> nearAll d [0, -0.1, -0.2, -0.312]
                                  _   -> False)
      map cvDelta (curvesOf AgainstReference Nothing (pair [noLap lec, nor, pia])) `shouldBe` [[], [], []]

    it "la fila y la banda son las del frente; con dos coches, la Δ del par" $ do
      let car d s = lec { ceDriver = d, ceCar = d, ceSectors = Just s }
          ver = car "VER" (28.9, 30.9, 29.4)
          four = pair [lec, nor, ver]
      frontSeries AgainstReference (Just "VER") four `shouldSatisfy` nearAll [0, -0.1, -0.2, -0.312]
      frontSeries AgainstReference Nothing four `shouldBe` frontSeries AgainstReference (Just "NOR") four
      frontSeries AgainstReference Nothing (pair [lec]) `shouldBe` []
      frontSeries AgainstReference Nothing (pair [noLap lec, nor, ver]) `shouldBe` []
      sequence_
        [ frontSeries b Nothing c `shouldBe` delta b c
        | b <- baselinesInOrder
        , c <- [Comparison.dummy, pair [nor, lec], pair [noLap lec, nor], pair [lec, noLap nor]] ]

    it "las vueltas de otras sesiones: detrás y tenues; al frente si se pulsan, y la de la sesión que se ve pasa a tenue" $ do
      let p3  = SessionKey 2026 21 Practice3
          lap = lec { ceSectors = Just (29.0, 31.0, 29.5) }
          lay f = map (\cv -> (curveKey cv, cvLayer cv)) (curvesWith AgainstReference f Comparison.dummy [(p3, lap)])
      lay Nothing `shouldBe` [("LEC · 2026-21-FP3", Faint), ("LEC", Behind), ("NOR", Front)]
      lay (Just "LEC · 2026-21-FP3") `shouldBe` [("NOR", Faint), ("LEC", Behind), ("LEC · 2026-21-FP3", Front)]
      curvesWith AgainstReference Nothing Comparison.dummy [] `shouldBe` curvesOf AgainstReference Nothing Comparison.dummy
      map cvDelta (filter ((== Just p3) . cvFrom) (curvesWith AgainstReference Nothing Comparison.dummy [(p3, lap)]))
        `shouldBe` [lapAgainst AgainstReference Comparison.dummy lap]

    it "el eje: con todas, salvo que otra sesión lo multiplique por más de axisBlowUp; sin la que se ve, con todas" $ do
      let p3  = SessionKey 2026 21 Practice3
          far = lec { ceSectors = Just (40.0, 45.0, 40.0) }
          cvs = curvesWith AgainstReference Nothing Comparison.dummy [(p3, far)]
          own = [cv | cv <- cvs, cvFrom cv == Nothing]
      axisValues cvs `shouldBe` concatMap cvDelta own
      axisValues cvs `shouldSatisfy` (\vs -> maximum vs < maximum (concatMap cvDelta cvs))
      axisValues [cv | cv <- cvs, cvFrom cv == Just p3] `shouldBe` concatMap cvDelta [cv | cv <- cvs, cvFrom cv == Just p3]
      axisValues [] `shouldBe` []
      let near  = lec { ceSectors = fmap (\(a, b, c') -> (a + 0.05, b + 0.05, c' + 0.05)) (ceSectors lec) }
          cvs'  = curvesWith AgainstReference Nothing Comparison.dummy [(p3, near)]
      axisValues cvs' `shouldBe` concatMap cvDelta cvs'

    it "el tiempo, o «sin vuelta» si le faltan los sectores aunque traiga texto" $ do
      map lapShown [lec, nor] `shouldBe` ["1:29.512", "1:29.345"]
      lapShown (lec { ceSectors = Nothing }) `shouldBe` "sin vuelta"

    it "el aviso solo contra la referencia y cuando la que no tiene vuelta es ella" $ do
      missingReference AgainstReference (pair [noLap lec, nor])
        `shouldBe` Just "LEC no tiene vuelta en esta sesión: elige otra referencia."
      missingReference AgainstFastest (pair [noLap lec, nor]) `shouldBe` Nothing
      missingReference AgainstReference (pair [lec, noLap nor]) `shouldBe` Nothing
      missingReference AgainstReference Comparison.dummy `shouldBe` Nothing
      missingReference AgainstReference (pair []) `shouldBe` Nothing
      missingReference AgainstFastest (pair []) `shouldBe` Nothing

    it "con coches y ninguno con vuelta, el mismo aviso con las dos bases (2026-11-24)" $ do
      let none = "Ninguno de los elegidos tiene vuelta en esta sesión: elige otro piloto."
      missingReference AgainstFastest (pair [noLap lec, noLap nor]) `shouldBe` Just none
      missingReference AgainstReference (pair [noLap lec, noLap nor]) `shouldBe` Just none
      missingReference AgainstFastest (pair [noLap lec]) `shouldBe` Just none

    it "ninguno con vuelta: con coches y todos sin ella; sin coches, no" $ do
      noneHasLap (pair [noLap lec, noLap nor]) `shouldBe` True
      noneHasLap (pair [noLap lec]) `shouldBe` True
      noneHasLap (pair [noLap lec, nor]) `shouldBe` False
      noneHasLap (pair [lec, nor]) `shouldBe` False
      noneHasLap (pair []) `shouldBe` False

    it "el aviso de un coche por su número, solo si aparece sin vuelta" $ do
      noLapFor "1" (pair [lec, noLap nor]) `shouldBe` Just "NOR no tiene vuelta en esta sesión"
      noLapFor "16" (pair [noLap lec, nor]) `shouldBe` Just "LEC no tiene vuelta en esta sesión"
      noLapFor "1" Comparison.dummy `shouldBe` Nothing
      noLapFor "44" (pair [lec, noLap nor]) `shouldBe` Nothing

    it "el desplegable «Δ contra»: sus dos bases, en orden, y sus claves de ida y vuelta" $ do
      map baselineLabel baselinesInOrder `shouldBe` ["Referencia", "Más rápido"]
      map baselineRole baselinesInOrder `shouldBe` ["referencia", "más rápido"]
      map (baselineFromKey . baselineKey) baselinesInOrder `shouldBe` map Just baselinesInOrder
      baselineFromKey "otra" `shouldBe` Nothing

    it "el desplegable de tipos: los tres, en orden; abre en el de hoy y se eligen el 1 y el 2" $ do
      map chartTypeLabel chartTypesInOrder
        `shouldBe` ["Delta por sectores", "Telemetría comparativa", "Lap Delta"]
      defaultChartType `shouldBe` SectorDelta
      filter chartTypeReady chartTypesInOrder `shouldBe` [SectorDelta, TelemetryTraces]
      map (chartTypeFromKey . chartTypeKey) chartTypesInOrder `shouldBe` map Just chartTypesInOrder
      chartTypeFromKey "otro" `shouldBe` Nothing
      filter chartTypeTraces chartTypesInOrder `shouldBe` [TelemetryTraces, LapDeltaBars]

    it "el desplegable del eje: sus claves de ida y vuelta" $ do
      map (axisFromKey . axisKey) axesInOrder `shouldBe` map Just axesInOrder
      axisFromKey "otro" `shouldBe` Nothing

    it "qué resta la Δ: el otro menos la base, según la base elegida" $ do
      fmap deltaFormula (pairWith AgainstReference Comparison.dummy) `shouldBe` Just "NOR − LEC"
      fmap deltaFormula (pairWith AgainstFastest Comparison.dummy) `shouldBe` Just "LEC − NOR"

    it "la base por posición: el más rápido de los que tienen vuelta" $ do
      baseIndex AgainstFastest [Nothing, ceSectors nor, ceSectors lec] `shouldBe` Just 1
      baseIndex AgainstReference [Nothing, ceSectors nor] `shouldBe` Nothing
      baseIndex AgainstFastest [Nothing, Nothing] `shouldBe` Nothing

  -- La vuelta del directo en una Q2: el 16 con la más rápida (la de Q1) vista entera, la
  -- última sin sectores y sin vuelta en Q2; el 1 con la más rápida sin sectores y lo
  -- demás entero.
  describe "Common.Comparison: el directo" $ do
    let quali  = (stateOf SessionStarted) {siName = "Qualifying", siPart = Just 2}
        sprint = quali {siName = "Sprint Qualifying"}
        lec = emptyLiveRow
          { ltCar = "16", ltDriver = "LEC", ltTeam = "Ferrari"
          , ltBestLap = "1:32.274", ltBestSectors = ["28.100", "39.000", "25.174"]
          , ltLastLap = "1:33.100", ltLastSectors = []
          , ltPartBests = ["1:32.274", "-"], ltPartBestSectors = [["28.100", "39.000", "25.174"], []] }
        nor = emptyLiveRow
          { ltCar = "1", ltDriver = "NOR", ltTeam = "McLaren"
          , ltBestLap = "1:32.500", ltBestSectors = []
          , ltLastLap = "1:32.900", ltLastSectors = ["28.300", "39.200", "25.400"]
          , ltPartBests = ["1:32.600", "1:32.500"]
          , ltPartBestSectors = [["28.200", "39.200", "25.200"], ["28.100", "39.200", "25.200"]] }
        rows        = [lec, nor]
        live s      = liveComparison (Just s) rows
        shownIn s   = map leShown . live s
        sectorsIn s = map (ceSectors . leEntry) . live s
    it "la más rápida, con sus sectores en segundos" $
      live quali [("16", FastestLap)]
        `shouldBe` [LiveEntry (MkComparisonEntry "16" "LEC" "1:32.274" Nothing (Just (28.1, 39.0, 25.174)) Nothing []) "1:32.274"]

    it "la última, con los suyos" $
      live quali [("1", LastLap)]
        `shouldBe` [LiveEntry (MkComparisonEntry "1" "NOR" "1:32.900" Nothing (Just (28.3, 39.2, 25.4)) Nothing []) "1:32.900"]

    it "la de una parte, con los suyos y su nombre: Q2, o SQ2 en la Sprint" $ do
      live quali [("1", PartLap 2)]
        `shouldBe` [LiveEntry (MkComparisonEntry "1" "NOR" "1:32.500" (Just "Q2") (Just (28.1, 39.2, 25.2)) Nothing []) "1:32.500"]
      map (cePart . leEntry) (live sprint [("1", PartLap 2)]) `shouldBe` [Just "SQ2"]

    it "sin vuelta en esa parte: «sin vuelta en Q2», sin barras" $ do
      shownIn quali [("16", PartLap 2)] `shouldBe` ["sin vuelta en Q2"]
      sectorsIn quali [("16", PartLap 2)] `shouldBe` [Nothing]
      shownIn sprint [("16", PartLap 2)] `shouldBe` ["sin vuelta en SQ2"]

    it "con tiempo y sin sectores, la más rápida y la última dicen «· sin sectores»" $ do
      shownIn quali [("1", FastestLap), ("16", LastLap)]
        `shouldBe` ["1:32.500 · sin sectores", "1:33.100 · sin sectores"]
      sectorsIn quali [("1", FastestLap), ("16", LastLap)] `shouldBe` [Nothing, Nothing]
      map (ceLap . leEntry) (live quali [("1", FastestLap), ("16", LastLap)]) `shouldBe` ["1:32.500", "1:33.100"]

    it "sin tiempo, «sin vuelta» y sin tiempo que pintar" $ do
      let out = liveComparison (Just quali) [lec {ltLastLap = "-", ltBestLap = ""}] [("16", LastLap), ("16", FastestLap)]
      map leShown out `shouldBe` ["sin vuelta", "sin vuelta"]
      map (ceLap . leEntry) out `shouldBe` ["", ""]

    it "un coche que no está en las filas: su número por nombre y «sin vuelta»" $
      live quali [("44", FastestLap)]
        `shouldBe` [LiveEntry (MkComparisonEntry "44" "44" "" Nothing Nothing Nothing []) "sin vuelta"]

    it "en el orden pedido: la referencia, primero" $ do
      map (ceDriver . leEntry) (live quali [("1", LastLap), ("16", FastestLap)]) `shouldBe` ["NOR", "LEC"]
      map (ceDriver . leEntry) (live quali [("16", FastestLap), ("1", LastLap)]) `shouldBe` ["LEC", "NOR"]

    it "la lista de pilotos: por número de verdad, reservas incluidos, sin las filas sin número" $ do
      let car n d = emptyLiveRow {ltCar = n, ltDriver = d}
      map deNumber (liveDrivers [car "16" "LEC", car "38" "BEA", car "" "XXX", car "3" "VER", car "10" "GAS", car "1" "NOR"])
        `shouldBe` ["1", "3", "10", "16", "38"]
      liveDrivers [lec] `shouldBe` [MkDriverEntry "16" "LEC" "Ferrari"]

    it "las vueltas que se ofrecen: la más rápida, la última y cada parte empezada" $ do
      lapChoicesOffered (Just (stateOf SessionStarted)) `shouldBe` [FastestLap, LastLap]
      lapChoicesOffered (Just quali) `shouldBe` [FastestLap, LastLap, PartLap 1, PartLap 2]
      lapChoicesOffered (Just quali {siPart = Nothing}) `shouldBe` [FastestLap, LastLap]
      lapChoicesOffered Nothing `shouldBe` [FastestLap, LastLap]

    it "en vivo: el feed con la sesión empezada y sin finalizar; desconocido o sin estado, también" $ do
      map (comparisonIsLive (Just Feed) . Just . stateOf)
          [SessionStarted, SessionChequered, SessionRedFlag, SessionUnknown "Nuevo"]
        `shouldBe` replicate 4 True
      map (comparisonIsLive (Just Feed) . Just . stateOf) [SessionInactive, SessionFinalised] `shouldBe` [False, False]
      comparisonIsLive (Just Feed) (Just (stateless "Singapore Grand Prix")) `shouldBe` True
      comparisonIsLive (Just Feed) Nothing `shouldBe` True
      comparisonIsLive (Just OpenF1) (Just (stateOf SessionStarted)) `shouldBe` False
      comparisonIsLive Nothing (Just (stateOf SessionStarted)) `shouldBe` False

    it "un sector que no se lee, o que falta, deja la vuelta sin barras" $ do
      let shown ss = map leShown (liveComparison (Just quali) [lec {ltLastSectors = ss}] [("16", LastLap)])
      shown ["28.300", "", "25.400"] `shouldBe` ["1:33.100 · sin sectores"]
      shown ["28.300", "39.200"] `shouldBe` ["1:33.100 · sin sectores"]
      shown ["28.300", "39.400", "25.400"] `shouldBe` ["1:33.100"]

  -- Lo que la tarjeta hace con el directo que le llega, y sus textos.
  describe "Common.Comparison: la tarjeta en vivo" $ do
    let rowsA   = [emptyLiveRow {ltCar = "16", ltDriver = "LEC"}]
        rowsB   = [emptyLiveRow {ltCar = "1", ltDriver = "NOR"}]
        started = Just (stateOf SessionStarted)
        step s  = liveCardStep (Just Feed) (Just (stateOf s))
        entry c d t secs = LiveEntry (MkComparisonEntry c d t Nothing secs Nothing []) ""
    it "sin haber visto el directo, nada que no esté en vivo la saca de FastF1" $ do
      liveCardStep (Just OpenF1) started rowsA Offline `shouldBe` Offline
      step SessionFinalised rowsA Offline `shouldBe` Offline
      step SessionInactive rowsA Offline `shouldBe` Offline

    it "en vivo sigue cada foto" $ do
      liveCardStep (Just Feed) started rowsA Offline `shouldBe` Following started rowsA
      liveCardStep (Just Feed) started rowsB (Following started rowsA) `shouldBe` Following started rowsB

    it "si deja de venir del feed a media sesión, se congela con lo último" $ do
      liveCardStep (Just OpenF1) started rowsB (Following started rowsA) `shouldBe` Frozen started rowsA
      liveCardStep Nothing started rowsB (Following started rowsA) `shouldBe` Frozen started rowsA
      liveCardStep (Just Feed) started rowsB (Frozen started rowsA) `shouldBe` Following started rowsB

    it "al finalizar, o al anunciarse la siguiente, se acaba con lo último hasta otra en vivo" $ do
      step SessionFinalised rowsB (Following started rowsA) `shouldBe` Ended started rowsA
      step SessionInactive rowsB (Following started rowsA) `shouldBe` Ended started rowsA
      step SessionFinalised rowsB (Frozen started rowsA) `shouldBe` Ended started rowsA
      liveCardStep (Just OpenF1) started rowsB (Ended started rowsA) `shouldBe` Ended started rowsA
      liveCardStep (Just Feed) started rowsB (Ended started rowsA) `shouldBe` Following started rowsB

    it "las filas que se pintan: las de cada estado, ninguna sin directo" $ do
      map liveCardRows [Following started rowsA, Frozen started rowsA, Ended started rowsA]
        `shouldBe` replicate 3 (Just (started, rowsA))
      liveCardRows Offline `shouldBe` Nothing

    it "con tiempo y sin sectores, «sin sectores» va debajo; si no, el texto en una línea" $ do
      liveLapLines (entry "1" "NOR" "1:33.100" Nothing) `shouldBe` ("1:33.100", Just "sin sectores")
      liveLapLines ((entry "1" "NOR" "1:33.100" (Just (30, 33, 30.1))) {leShown = "1:33.100"})
        `shouldBe` ("1:33.100", Nothing)
      liveLapLines ((entry "1" "NOR" "" Nothing) {leShown = "sin vuelta en Q2"}) `shouldBe` ("sin vuelta en Q2", Nothing)

    it "los avisos en directo dicen el texto de la vuelta" $ do
      let lec = (entry "16" "LEC" "1:33.100" Nothing) {leShown = "1:33.100 · sin sectores"}
          nor = (entry "1" "NOR" "1:32.900" (Just (28.3, 39.2, 25.4))) {leShown = "1:32.900"}
      liveMissingReference AgainstReference [lec, nor] `shouldBe` Just "LEC: 1:33.100 · sin sectores. Elige otra referencia."
      liveMissingReference AgainstFastest [lec, nor] `shouldBe` Nothing
      liveMissingReference AgainstReference [nor, lec] `shouldBe` Nothing
      liveNoLapFor "16" [lec, nor] `shouldBe` Just "LEC: 1:33.100 · sin sectores"
      liveNoLapFor "1" [lec, nor] `shouldBe` Nothing
      endedNotice `shouldBe` "Sesión acabada: lo último del directo"

    it "los elegidos en una parrilla nueva: el que está se queda; el que no, el primero libre, y si no hay, sale" $ do
      keepCars ["1", "3", "16", "38"] ["16", "1"] `shouldBe` ["16", "1"]
      keepCars ["1", "3", "38"] ["16", "1"] `shouldBe` ["3", "1"]
      keepCars ["1", "3", "38"] ["1", "16"] `shouldBe` ["1", "3"]
      keepCars ["3", "38"] ["16", "1"] `shouldBe` ["3", "38"]
      keepCars [] ["16", "1"] `shouldBe` []
      keepCars ["3", "16"] ["16", "1", "44", "63"] `shouldBe` ["16", "3"]

    prop "en una parrilla nueva: solo coches de ella, sin repetidos, sin crecer, y los que siguen en su orden" $
      let grid = sublistOf ["1", "3", "16", "38", "44"]
          pick = sublistOf ["1", "16", "44", "81", "63"]
       in forAll ((,) <$> grid <*> pick) $ \(cs, chosen) ->
            let kept = keepCars cs chosen
             in counterexample (show kept) $
                  all (`elem` cs) kept && nub kept == kept && length kept <= length chosen
                    && filter (`elem` cs) chosen `isSubsequenceOf` kept

    it "la referencia nueva: la vieja ocupa su sitio si estaba entre los demás; si no, sale" $ do
      pickReference "1" ["16", "1", "3"] `shouldBe` ["1", "16", "3"]
      pickReference "44" ["16", "1", "3"] `shouldBe` ["44", "1", "3"]
      pickReference "16" ["16", "1"] `shouldBe` ["16", "1"]
      pickReference "16" [] `shouldBe` ["16"]

    it "añadir va al final, sin repetir y hasta cinco; quitar no toca la referencia ni la deja sola" $ do
      addCar "3" ["16", "1"] `shouldBe` ["16", "1", "3"]
      addCar "1" ["16", "1"] `shouldBe` ["16", "1"]
      addCar "44" ["16", "1", "3", "63", "81"] `shouldBe` ["16", "1", "3", "63", "81"]
      removeCar "1" ["16", "1", "3"] `shouldBe` ["16", "3"]
      removeCar "16" ["16", "1", "3"] `shouldBe` ["16", "1", "3"]
      removeCar "1" ["16", "1"] `shouldBe` ["16", "1"]
      removeCar "44" ["16", "1", "3"] `shouldBe` ["16", "1", "3"]

    prop "elegir, añadir y quitar: la referencia primero, sin repetidos, de 1 a 5" $
      let car  = elements ["1", "3", "16", "44", "63", "81"]
          edit = (,) <$> elements ["referencia", "añadir", "quitar"] <*> car
          apply cars (op, c) = case (op :: String) of
            "referencia" -> pickReference c cars
            "añadir"     -> addCar c cars
            _            -> removeCar c cars
       in forAll ((,) <$> car <*> listOf edit) $ \(start, es) ->
            let cars = foldl apply [start] es
             in counterexample (show cars) $
                  not (null cars) && length cars <= maxCars && length cars == length (nub cars)

    it "con grupos: los de la tarjeta se quedan, los del grupo que no están entran detrás y el que no cabe, aparte" $ do
      let grid = [ MkDriverEntry n c "" | (n, c) <- [("16", "LEC"), ("1", "NOR"), ("3", "VER"), ("44", "HAM"), ("63", "RUS"), ("81", "PIA")] ]
          only ds = [GroupPick ds Nothing]
          car n c = AddedCar n c
      withGroups grid ["16", "1"] (only ["VER"]) `shouldBe` WithGroups ["16", "1", "3"] [car "3" "VER"] []
      withGroups grid ["16", "1"] (only ["LEC"]) `shouldBe` WithGroups ["16", "1"] [] []
      withGroups grid ["16", "1"] (only ["NOR", "VER", "VER", "ALO"]) `shouldBe` WithGroups ["16", "1", "3"] [car "3" "VER"] []
      withGroups grid ["16", "1", "63"] (only ["VER", "HAM", "PIA"])
        `shouldBe` WithGroups ["16", "1", "63", "3", "44"] [car "3" "VER", car "44" "HAM"] [car "81" "PIA"]
      withGroups grid [] (only ["VER"]) `shouldBe` WithGroups [] [] []

    it "con la sesión de un grupo: su vuelta tras sus pilotos; sin pilotos, la de la referencia; lo del final es lo que no cabe" $ do
      let grid = [ MkDriverEntry n c "" | (n, c) <- [("16", "LEC"), ("1", "NOR"), ("3", "VER"), ("44", "HAM"), ("63", "RUS")] ]
          p1   = SessionKey 2026 21 Practice1
          p3   = SessionKey 2026 21 Practice3
      withGroups grid ["16", "1"] [GroupPick ["VER"] (Just p1), GroupPick ["HAM"] Nothing]
        `shouldBe` WithGroups ["16", "1", "3", "44"] [AddedCar "3" "VER", AddedLap p1 "VER", AddedCar "44" "HAM"] []
      withGroups grid ["16", "1"] [GroupPick [] (Just p3)] `shouldBe` WithGroups ["16", "1"] [AddedLap p3 "LEC"] []
      withGroups grid ["16", "1"] [GroupPick ["LEC"] (Just p3)] `shouldBe` WithGroups ["16", "1"] [AddedLap p3 "LEC"] []
      withGroups grid ["16", "1", "63"] [GroupPick ["VER"] (Just p1), GroupPick ["HAM"] Nothing]
        `shouldBe` WithGroups ["16", "1", "63", "3"] [AddedCar "3" "VER", AddedLap p1 "VER"] [AddedCar "44" "HAM"]
      let g = withGroups grid ["16", "1"] [GroupPick ["VER"] (Just p1), GroupPick [] (Just p3), GroupPick ["NOR"] (Just p1)]
      addedCars g `shouldBe` ["3"]
      addedLaps g `shouldBe` [(p1, ["VER"]), (p3, ["LEC"])]
      wgLeftOut g `shouldBe` [AddedLap p1 "NOR"]

    it "la vuelta de otra sesión, contra la base de la que se ve" $ do
      let e d s = MkComparisonEntry d d "" Nothing (Just s) Nothing []
          c = Comparison.dummy {lcEntries = [e "LEC" (27.203, 32.235, 35.602), e "NOR" (26.783, 31.744, 35.717)]}
          p3 = e "LEC" (27.193, 32.492, 35.506)
          near xs ys = length xs == length ys && and (zipWith (\a b -> abs (a - b) < 1e-9) xs ys)
      lapAgainst AgainstReference c p3 `shouldSatisfy` near [0, -0.010, 0.247, 0.151]
      lapAgainst AgainstFastest c p3 `shouldSatisfy` near [0, 0.410, 1.158, 0.947]
      lapAgainst AgainstReference c (p3 {ceSectors = Nothing}) `shouldBe` []
      lapAgainst AgainstReference (c {lcEntries = []}) p3 `shouldBe` []

    prop "con grupos: la tarjeta primero y entera, sin repetidos, hasta cinco, y nadie a la vez dentro y fuera" $
      let grid  = [ MkDriverEntry n c "" | (n, c) <- [("16", "LEC"), ("1", "NOR"), ("3", "VER"), ("44", "HAM"), ("63", "RUS"), ("81", "PIA")] ]
          own   = sublistOf ["16", "1", "3", "44", "63"]
          pick  = GroupPick <$> listOf (elements ["LEC", "NOR", "VER", "HAM", "RUS", "PIA", "ALO"])
                            <*> elements [Nothing, Just (SessionKey 2026 21 Practice1), Just (SessionKey 2025 22 Qualifying)]
       in forAll ((,) <$> own <*> listOf pick) $ \(o, ps) ->
            let WithGroups cars added out = withGroups grid o ps
             in counterexample (show (cars, added, out)) $
                  take (length o) cars == o && nub cars == cars && drop (length o) cars == [n | AddedCar n _ <- added]
                    && nub (added <> out) == added <> out
                    && (null o || length o + length added == min maxCars (length o + length added + length out))
                    && all (`notElem` [n | AddedCar n _ <- out]) cars

    it "al abrir ya en directo: P1 contra P2, sin contar las filas sin número" $ do
      let at p c = emptyLiveRow {ltPosition = p, ltCar = c}
      leadingPair [at 3 "44", at 2 "1", at 1 "16"] `shouldBe` Just ("16", "1")
      leadingPair [at 1 "", at 3 "44", at 2 "1"] `shouldBe` Just ("1", "44")
      leadingPair [at 1 "16"] `shouldBe` Nothing

  -- El mando de la vuelta: la regla de la cabecera y el desplegable corto de cada piloto.
  describe "Common.Comparison: el mando de la vuelta" $ do
    let race   = stateOf SessionStarted
        quali  = race {siName = "Qualifying", siPart = Just 2}
        sprint = quali {siName = "Sprint Qualifying"}
    it "cada vuelta se guarda con su clave y se lee de vuelta; lo que no es una vuelta, no" $ do
      map lapChoiceKey [FastestLap, LastLap, PartLap 2] `shouldBe` ["fastest", "last", "part-2"]
      map (lapChoiceFromKey . lapChoiceKey) [FastestLap, LastLap, PartLap 1, PartLap 3]
        `shouldBe` map Just [FastestLap, LastLap, PartLap 1, PartLap 3]
      map lapChoiceFromKey ["part-0", "part-x", "rapida", ""] `shouldBe` replicate 4 Nothing

    it "los nombres: en la cabecera y en el corto; la parte, Q o SQ" $ do
      map (lapChoiceLabel (Just quali)) [FastestLap, LastLap, PartLap 2] `shouldBe` ["más rápida", "última", "Q2"]
      lapChoiceLabel (Just sprint) (PartLap 2) `shouldBe` "SQ2"
      map (lapChoiceShort (Just quali)) [FastestLap, LastLap, PartLap 1] `shouldBe` ["rápida", "última", "Q1"]

    it "la vuelta de un piloto: su excepción, la regla o, si no se ofrecen, la más rápida" $ do
      let offered = lapChoicesOffered (Just quali)
      lapFor offered (PartLap 2) Nothing `shouldBe` PartLap 2
      lapFor offered (PartLap 2) (Just LastLap) `shouldBe` LastLap
      lapFor offered (PartLap 3) Nothing `shouldBe` FastestLap
      lapFor offered LastLap (Just (PartLap 3)) `shouldBe` LastLap
      lapFor (lapChoicesOffered (Just race)) (PartLap 2) Nothing `shouldBe` FastestLap

    it "los botones: con FastF1, «más rápida» y «última» apagada; en directo, los que se ofrecen" $ do
      lapButtons Nothing `shouldBe` [(FastestLap, "más rápida", True), (LastLap, "última", False)]
      lapButtons (Just (Just quali))
        `shouldBe` [(FastestLap, "más rápida", True), (LastLap, "última", True), (PartLap 1, "Q1", True), (PartLap 2, "Q2", True)]

    it "los cortos: con FastF1, apagados en «rápida»; en directo, la regla y la excepción que difiere" $ do
      map (\p -> (lpValue p, lpDiffers p, lpEnabled p)) (lapPicks Nothing LastLap [Just LastLap, Nothing])
        `shouldBe` replicate maxCars (FastestLap, False, False)
      map (\p -> (lpValue p, lpDiffers p, lpEnabled p)) (lapPicks (Just (Just race)) LastLap [Nothing, Just FastestLap])
        `shouldBe` [(LastLap, False, True), (FastestLap, True, True)]
      map (\p -> (lpValue p, lpDiffers p)) (lapPicks (Just (Just race)) (PartLap 2) [Nothing, Just LastLap])
        `shouldBe` [(FastestLap, False), (LastLap, True)]
      map lpOptions (take 1 (lapPicks (Just (Just quali)) FastestLap [Nothing, Nothing]))
        `shouldBe` [[(FastestLap, "rápida"), (LastLap, "última"), (PartLap 1, "Q1"), (PartLap 2, "Q2")]]
      map lpDiffers (lapPicks (Just (Just race)) LastLap [Nothing, Just FastestLap, Nothing])
        `shouldBe` [False, True, False]
      lapPicks (Just (Just race)) LastLap [] `shouldBe` []

  -- Las trazas del tipo 3 sobre dos vueltas de juguete: la referencia, 100 s y 4000 m
  -- con S1 y S2 a los 1200 y 2800 m; el otro, 110 s y 4200 m, a los 1300 y 2900 m.
  -- Los valores, de GHC.
  -- La columna Best Lap: qué se marca en negrita (la más rápida de la sesión) y en
  -- morado (la más rápida de la parte en curso, o de la sesión si no hay partes).
  describe "las marcas de Best Lap" $ do
    let row best part =
          emptyLiveRow { ltPosition = 1, ltDriver = "X", ltBestLap = best, ltPartBestLap = part }
    it "lee los tiempos de vuelta, y no lo que no lo es" $ do
      map lapSeconds ["1:23.456", "59.876", " 1:00.000 "] `shouldBe` [Just 83.456, Just 59.876, Just 60]
      map lapSeconds ["-", "", "LAP 3", "1:2:3"] `shouldBe` replicate 4 Nothing

    it "sin partes, las dos marcas van juntas en la más rápida" $
      bestLapMarks [row "1:31.0" "", row "1:30.5" "", row "-" ""]
        `shouldBe` [(False, False), (True, True), (False, False)]

    it "con partes, la negrita es la de la sesión y el morado el de la parte en curso" $
      bestLapMarks [row "1:30.0" "1:31.2", row "1:30.4" "1:30.9", row "1:31.0" "-"]
        `shouldBe` [(True, False), (False, True), (False, False)]

    it "si la de la parte es también la de la sesión, las dos en la misma fila; un empate marca a los dos" $ do
      bestLapMarks [row "1:30.0" "1:30.0", row "1:30.4" "1:30.9"] `shouldBe` [(True, True), (False, False)]
      bestLapMarks [row "1:30.0" "", row "1:30.0" ""] `shouldBe` [(True, True), (True, True)]

    it "sin ningún tiempo no se marca nada" $
      bestLapMarks [row "-" "", row "" ""] `shouldBe` [(False, False), (False, False)]

  -- Las rayas de la tabla de una clasificación, con la forma de la Q de Malasia: 22
  -- coches, [22, 16, 10] por parte, y los eliminados abajo cuando el feed los marca.
  -- El 107 % de la Q1, con la Q de Bakú a las 12:10:30 UTC: corte 1:53.171, BOT con
  -- 1:48.290 todavía marcado por el feed como fuera, HAM con 1:57.767 y PER sin vuelta.
  describe "cutOffLabel y overCutOff" $ do
    let q1 state cut = raceSessionFixture
          { siType = "Qualifying", siName = "Qualifying", siPart = Just 1
          , siState = Just (StateReading state Heard), siCutOffTime = cut }
        qrow n d best = emptyLiveRow
          { ltPosition = n, ltDriver = d, ltBestLap = best, ltPartBests = [best, "-", "-"]
          , ltCutoff = True }
        baku = [qrow 9 "BOT" "1:48.290", qrow 18 "HAM" "1:57.767", qrow 22 "PER" "-"]
    it "junto al título, el corte solo en la Q1" $ do
      cutOffLabel (q1 SessionStarted (Just "1:45.800")) `shouldBe` Just "107 %: 1:45.800"
      cutOffLabel (q1 SessionStarted (Just "1:43.230")) {siPart = Just 2} `shouldBe` Nothing
      cutOffLabel (q1 SessionStarted Nothing) `shouldBe` Nothing

    it "mientras la Q1 rueda, solo quien tiene vuelta más lenta que el corte, aunque el feed marque a más" $
      overCutOff (Just (q1 SessionStarted (Just "1:53.171"))) baku `shouldBe` [False, True, False]

    it "desde la bandera de la Q1, también quien no tiene vuelta" $
      overCutOff (Just (q1 SessionChequered (Just "1:53.171"))) baku `shouldBe` [False, True, True]

    it "si el feed no lo marca, tampoco: ni con vuelta lenta ni tras la bandera" $
      -- Los tiempos son los de Bakú; la marca apagada es el caso contrario al de BOT,
      -- que no se vio en la grabación (el feed nunca marcó tarde).
      overCutOff (Just (q1 SessionChequered (Just "1:53.171"))) (map (\r -> r {ltCutoff = False}) baku)
        `shouldBe` [False, False, False]

    it "fuera de la Q1, nadie" $ do
      overCutOff (Just (q1 SessionStarted (Just "1:53.171")) {siPart = Just 2}) baku
        `shouldBe` [False, False, False]
      overCutOff Nothing baku `shouldBe` [False, False, False]

  describe "rowBreaks" $ do
    let quali name part = Just raceSessionFixture
          {siType = "Qualifying", siName = name, siPart = Just part, siEntries = [22, 16, 10]}
        grid knocked = [ emptyLiveRow
                           { ltPosition = n, ltDriver = "X", ltBestLap = "-"
                           , ltKnockedOut = n > knocked }
                       | n <- [1 .. 22] ]
        breaks s rows = [ (ltPosition r, b) | (r, Just b) <- zip rows (rowBreaks s rows) ]
    it "en la Q1, y tras su bandera hasta que el feed marca, la raya roja encima del 17" $
      -- El orden cambia durante ~1:40 tras la bandera; el feed marca a los seis unos
      -- seis minutos después, a la vez que la parte pasa a la Q2.
      breaks (quali "Qualifying" 1) (grid 22) `shouldBe` [(17, BreakCut)]

    it "en la Q2, los de la Q1 bajo su raya y la roja encima del 11" $
      breaks (quali "Qualifying" 2) (grid 16)
        `shouldBe` [(11, BreakCut), (17, BreakKnockedOut "fuera en Q1")]

    it "en la Q3, una raya por parte y ninguna roja" $
      breaks (quali "Qualifying" 3) (grid 10)
        `shouldBe` [(11, BreakKnockedOut "fuera en Q2"), (17, BreakKnockedOut "fuera en Q1")]

    it "en la Sprint, la parte con su nombre" $
      breaks (quali "Sprint Qualifying" 2) (grid 16)
        `shouldBe` [(11, BreakCut), (17, BreakKnockedOut "fuera en SQ1")]

    it "fuera de clasificación, sin parte o sin sesión, ninguna raya" $ do
      breaks (Just raceSessionFixture) (grid 22) `shouldBe` []
      breaks Nothing (grid 16) `shouldBe` []

  -- «Columnas ▾» de Live Timing: Pos y Driver no se cierran, y de Gap, Interval, Last
  -- Lap, Best Lap y Estado siempre queda una; Team, libre.
  describe "Common.Columns" $ do
    let countsForOne = [ColGap, ColInterval, ColLastLap, ColBestLap, ColState]
    it "las once columnas en orden, y en el menú todas menos Pos y Driver" $ do
      map liveColumnLabel liveColumnsInOrder
        `shouldBe` ["Pos", "Driver", "Team", "Gap", "Interval", "Last Lap", "Best Lap", "S1", "S2", "S3", "Estado"]
      menuColumns `shouldBe` [ColTeam, ColGap, ColInterval, ColLastLap, ColBestLap, ColS1, ColS2, ColS3, ColState]
      -- Los tres sectores comparten clase.
      length (nub (map liveColumnClass liveColumnsInOrder)) `shouldBe` 9

    it "Pos y Driver no se cierran nunca; Team, siempre" $ do
      map (canClose Set.empty) [ColPos, ColDriver, ColTeam] `shouldBe` [False, False, True]
      canClose (Set.fromList (drop 1 countsForOne)) ColTeam `shouldBe` True

    it "la última abierta de las que cuentan no se cierra, y cerrarla no cambia nada" $ do
      let closed = Set.fromList (drop 1 countsForOne)
      canClose closed ColGap `shouldBe` False
      toggleColumn ColGap False closed `shouldBe` closed
      shownColumns menuColumns closed `shouldBe` [ColPos, ColDriver, ColTeam, ColGap, ColS1, ColS2, ColS3]

    it "abrir una columna la vuelve a pintar en su sitio" $
      shownColumns menuColumns (toggleColumn ColInterval True (Set.fromList [ColInterval, ColTeam]))
        `shouldBe` [ColPos, ColDriver, ColGap, ColInterval, ColLastLap, ColBestLap, ColS1, ColS2, ColS3, ColState]

    it "moveTo lleva una columna a su posición" $
      moveTo ColState 0 menuColumns
        `shouldBe` [ColState, ColTeam, ColGap, ColInterval, ColLastLap, ColBestLap, ColS1, ColS2, ColS3]

    it "stepUp no sube la primera" $
      stepUp ColTeam menuColumns `shouldBe` menuColumns

    it "stepDown no baja la última" $
      stepDown ColState menuColumns `shouldBe` menuColumns

    it "stepDown baja una posición" $
      stepDown ColTeam menuColumns
        `shouldBe` [ColGap, ColTeam, ColInterval, ColLastLap, ColBestLap, ColS1, ColS2, ColS3, ColState]

    it "shownColumns respeta el orden dado y salta las cerradas" $
      shownColumns [ColState, ColTeam, ColGap, ColInterval, ColLastLap, ColBestLap, ColS1, ColS2, ColS3]
                   (Set.fromList [ColTeam, ColS2])
        `shouldBe` [ColPos, ColDriver, ColState, ColGap, ColInterval, ColLastLap, ColBestLap, ColS1, ColS3]

    prop "cierre lo que se cierre, en el orden que sea, siempre queda una de las que cuentan" $ \order ->
      let cols = [toEnum (abs n `mod` length liveColumnsInOrder) | n <- order :: [Int]]
          closed = foldl (\h c -> toggleColumn c False h) Set.empty cols
       in any (`Set.notMember` closed) countsForOne
            && Set.notMember ColPos closed && Set.notMember ColDriver closed

    it "liveColumnKey: un nombre por columna" $
      map liveColumnKey liveColumnsInOrder
        `shouldBe` ["pos", "driver", "team", "gap", "interval", "last", "best", "s1", "s2", "s3", "state"]

    it "columnsFromSaved: la que falta va tras su vecina anterior de fábrica" $
      columnsFromSaved "abcd" T.singleton (["c", "a"], []) `shouldBe` ("cdab", [])

    it "columnsFromSaved: la primera de fábrica que falta va delante" $
      columnsFromSaved "abcd" T.singleton (["c", "b"], ["b"]) `shouldBe` ("acdb", ["b"])

    it "columnsFromSaved: un nombre que no se conoce se ignora, en el orden y en las cerradas" $
      columnsFromSaved "abcd" T.singleton (["d", "foo", "c", "b", "a"], ["foo", "b"])
        `shouldBe` ("dcba", ["b"])

    it "cerradas guardadas que cerrarían todas las que cuentan: queda abierta la última" $
      liveColumnsFromSaved (Just (map liveColumnKey menuColumns, ["gap", "interval", "last", "best", "state"]))
        `shouldBe` (menuColumns, Set.fromList [ColGap, ColInterval, ColLastLap, ColBestLap])

    it "las de fábrica no se guardan, y lo guardado vuelve tal cual" $ do
      liveColumnsToSaved (menuColumns, Set.empty) `shouldBe` Nothing
      liveColumnsFromSaved Nothing `shouldBe` (menuColumns, Set.empty)
      let moved = (moveTo ColState 0 menuColumns, Set.fromList [ColTeam])
      liveColumnsToSaved moved
        `shouldBe` Just (["state", "team", "gap", "interval", "last", "best", "s1", "s2", "s3"], ["team"])
      liveColumnsFromSaved (liveColumnsToSaved moved) `shouldBe` moved

    it "lo guardado sin sectores se lee con S1, S2 y S3 abiertas tras Best Lap" $ do
      liveColumnsFromSaved (Just (["state", "team", "gap", "interval", "last", "best"], ["team"]))
        `shouldBe` ( [ColState, ColTeam, ColGap, ColInterval, ColLastLap, ColBestLap, ColS1, ColS2, ColS3]
                   , Set.fromList [ColTeam] )
      liveColumnsFromSaved (Just (["best", "team", "gap", "interval", "last", "state"], []))
        `shouldBe` ( [ColBestLap, ColS1, ColS2, ColS3, ColTeam, ColGap, ColInterval, ColLastLap, ColState]
                   , Set.empty )

    it "Pilotos: Piloto se cierra sin condición, de Puntos y Victorias queda una, y Pos y Clave son fijas" $ do
      canClose Set.empty DriverName `shouldBe` True
      canClose (Set.fromList [DriverPoints]) DriverWins `shouldBe` False
      map (canClose (Set.fromList [DriverName])) [DriverPos, DriverCode] `shouldBe` [False, False]
      menuColumns `shouldBe` [DriverName, DriverPoints, DriverWins]

    it "Constructores: de Puntos y Victorias queda una, y Pos y Constructor son fijas" $ do
      canClose Set.empty ConstructorPoints `shouldBe` True
      canClose (Set.fromList [ConstructorPoints]) ConstructorWins `shouldBe` False
      map (canClose Set.empty) [ConstructorPos, ConstructorName] `shouldBe` [False, False]
      menuColumns `shouldBe` [ConstructorPoints, ConstructorWins]

    it "Pilotos con Victorias delante y Piloto cerrada: Pos, Clave, Victorias y Puntos" $
      shownColumns (moveTo DriverWins 0 menuColumns) (toggleColumn DriverName False Set.empty)
        `shouldBe` [DriverPos, DriverCode, DriverWins, DriverPoints]

    it "sectorCell: valor con su color, previo sin color, y «-» si no hay nada" $ do
      sectorCell (SectorMark "26.050" "" True True) `shouldBe` ("26.050", Just SectorOverall)
      sectorCell (SectorMark "26.050" "" False True) `shouldBe` ("26.050", Just SectorPersonal)
      sectorCell (SectorMark "26.050" "" False False) `shouldBe` ("26.050", Just SectorPlain)
      sectorCell (SectorMark "" "25.900" True True) `shouldBe` ("25.900", Nothing)
      sectorCell (SectorMark "" "" True True) `shouldBe` ("-", Nothing)

    it "sectorClass: una clase por color y vacía sin color" $ do
      map sectorClass [Just SectorOverall, Just SectorPersonal, Just SectorPlain, Nothing]
        `shouldBe` ["live-timing__sector--fastest", "live-timing__sector--personal", "live-timing__sector--plain", ""]

  describe "Common.Traces" $ do
    let near a b = abs (a - b) < 1e-9
        close a b = abs (a - b) <= 1e-6 * max 1 (abs b)
        three = TraceRows channelsInOrder
        speed = TraceRows [Speed]
        layoutPieces r = let l = traceLayout r in tlTop l : tlSpan l ++ [tlBottom l]
        grown s ps = let g = sum (map tpGrow ps) in map (\p -> tpBasis p + tpGrow p / g * s) ps
        nearAll xs ys = length xs == length ys && and (zipWith near xs ys)
        tp t d s th b = MkTracePoint t d s th b
        car c sectors frontiers trace = MkComparisonEntry
          { ceCar = c, ceDriver = c, ceLap = "", cePart = Nothing
          , ceSectors = Just sectors, ceFrontiers = Just frontiers, ceTrace = trace }
        ref = car "16" (30, 40, 30) (1200, 2800)
                [tp 0 0 100 1 0, tp 50 2000 300 0.5 1, tp 100 4000 200 0 0]
        other = car "1" (35, 40, 35) (1300, 2900)
                  [tp 0 0 90 1 0, tp 60 2100 280 0.4 1, tp 110 4200 190 0 0]
    it "tres filas de arriba abajo: velocidad 75, acelerador 50 y freno 20, con 19 de rótulo" $ do
      map channelLabel channelsInOrder `shouldBe` ["km/h", "Acelerador %", "Freno"]
      map (channelHeight three) channelsInOrder `shouldBe` [75, 50, 20]
      map (channelTop three) channelsInOrder `shouldBe` [19, 113, 182]
      tracesHeight three `shouldBe` 218
      channelsSpan three `shouldBe` (19, 202)

    it "los canales: en «Telemetría comparativa», los elegidos de arriba abajo; en los demás, ninguno" $ do
      map (`traceChannels` channelsInOrder) chartTypesInOrder `shouldBe` [[], channelsInOrder, []]
      traceChannels TelemetryTraces [Brake, Speed] `shouldBe` [Speed, Brake]
      traceChannels SectorDelta [Brake] `shouldBe` []
      channelTop speed Speed `shouldBe` 19
      tracesHeight speed `shouldBe` 185
      channelsSpan speed `shouldBe` (19, 169)

    it "la velocidad mide 150 si va sola, 100 con otra fila y 75 con las otras dos" $ do
      channelHeight speed Speed `shouldBe` 150
      map (\o -> channelHeight (TraceRows [Speed, o]) Speed) [Throttle, Brake] `shouldBe` [100, 100]
      channelHeight three Speed `shouldBe` 75

    it "los trozos sin crecer suman el alto del lienzo, con las filas en orden entre sus aires" $ do
      map (sum . map tpBasis . layoutPieces) [speed, three] `shouldBe` [tracesHeight speed, tracesHeight three]
      map tpChannel (layoutPieces three)
        `shouldBe` [Nothing, Just Speed, Nothing, Just Throttle, Nothing, Just Brake, Nothing]
      map tpChannel (layoutPieces speed) `shouldBe` [Nothing, Just Speed, Nothing]

    it "los pesos: en el tipo 3 cada fila su alto y cada aire la mitad; en el 2, todo a la velocidad" $ do
      map tpGrow (layoutPieces three) `shouldBe` [9.5, 100, 9.5, 50, 9.5, 20, 8]
      map tpGrow (layoutPieces speed) `shouldBe` [0, 1, 0]
      pieceFlex (TracePiece (Just Throttle) 50 50) `shouldBe` "flex: 50.000 0 50.0px"
      spanPiece (tlSpan (traceLayout three)) `shouldBe` TracePiece Nothing 183 189

    prop "con las tres, al crecer, las filas crecen 100 : 50 : 20, cada aire la mitad que ellas y suman lo crecido" $
      \(NonNegative s) ->
        let hs = grown s (layoutPieces three)
            t = s / 206.5
         in close (sum hs) (tracesHeight three + s)
              && close (hs !! 1) (75 + 100 * t) && close (hs !! 3) (50 + 50 * t) && close (hs !! 5) (20 + 20 * t)
              && all (\i -> close (hs !! i) (19 + 9.5 * t)) [0, 2, 4]
              && close (hs !! 6) (16 + 8 * t)

    prop "la velocidad sola se queda todo lo que crece" $ \(NonNegative s) ->
      grown s (layoutPieces speed) == [19, 150 + s, 16]

    it "una sola gráfica que no es la velocidad, con su alto de hoy (2026-11-23 (m))" $ do
      map (\c -> channelHeight (TraceRows [c]) c) [Throttle, Brake] `shouldBe` [50, 20]
      map (tracesHeight . TraceRows . pure) [Throttle, Brake] `shouldBe` [85, 55]
      map tpGrow (layoutPieces (TraceRows [Brake])) `shouldBe` [0, 1, 0]

    prop "una sola gráfica, la que sea, se queda todo lo que crece" $ \(NonNegative s) ->
      all (\c -> grown s (layoutPieces (TraceRows [c])) == [19, channelHeight (TraceRows [c]) c + s, 16]) channelsInOrder

    it "sin la velocidad, el acelerador y el freno guardan su 50 : 20" $
      map tpGrow (layoutPieces (TraceRows [Throttle, Brake])) `shouldBe` [9.5, 50, 9.5, 20, 8]

    it "«Gráficas ▾»: marcar pone el canal en su sitio, desmarcar lo quita, y la última no se desmarca" $ do
      toggleChannel Speed [Throttle, Brake] `shouldBe` channelsInOrder
      toggleChannel Throttle channelsInOrder `shouldBe` [Speed, Brake]
      toggleChannel Brake [Brake] `shouldBe` [Brake]
      toggleChannel Speed [Brake] `shouldBe` [Speed, Brake]

    it "una sola gráfica que no es la velocidad: a la derecha si caben, si no debajo; con la velocidad o con más, nada (2026-11-24)" $ do
      map (chartFirstFor 900 . pure) [Throttle, Brake] `shouldBe` [Just FirstSide, Just FirstSide]
      chartFirstFor 608 [Brake] `shouldBe` Just FirstStacked
      chartFirstFor chartFirstSideMin [Brake] `shouldBe` Just FirstSide
      chartFirstFor (chartFirstSideMin - 1) [Throttle] `shouldBe` Just FirstStacked
      map (chartFirstFor 900) [[Speed], [Throttle, Brake], channelsInOrder, []] `shouldBe` replicate 4 Nothing

    it "el acomodo va apilado a cualquier ancho, con la tabla y la gráfica a todo el ancho" $ do
      clStacked (cardLayout 1912) `shouldBe` False
      stackedLayout 1912 `shouldSatisfy` \l -> clStacked l && clControl l == 1912 && clChart l == 1912
      stackedLayout 300 `shouldBe` cardLayout 300

    it "las zonas del acomodo: un renglón por piloto con su vuelta, «+» debajo, y los ajustes a la derecha o debajo" $ do
      chartFirstAreas FirstSide 5 False 5 `shouldBe`
        [ "chart chart chart chart chart", "legend legend legend legend legend"
        , ". p0 l0 . list", ". p1 l1 . list", ". p2 l2 . list", ". p3 l3 . list", ". p4 l4 . list"
        , "note note note note note" ]
      chartFirstAreas FirstStacked 2 True 2 `shouldBe`
        [ "chart chart chart chart", "legend legend legend legend"
        , ". p0 l0 .", ". p1 l1 .", ". add . ."
        , "adj adj adj adj", "note note note note" ]
      -- Más tiempos que coches (la respuesta aún es la de antes) y nada todavía.
      chartFirstAreas FirstStacked 1 False 2 `shouldBe`
        ["chart chart chart chart", "legend legend legend legend", ". p0 l0 .", ". . l1 .", "adj adj adj adj", "note note note note"]
      chartFirstAreas FirstSide 0 False 0 `shouldBe`
        ["chart chart chart chart chart", "legend legend legend legend legend", ". . . . list", "note note note note note"]

    prop "las zonas del acomodo: cada renglón con las mismas columnas, y cada piloto y cada vuelta una sola vez" $
      forAll ((,,,) <$> elements [FirstSide, FirstStacked] <*> choose (0, 5) <*> arbitrary <*> choose (0, 5)) $ \(f, cars, add, laps) ->
        let rows  = map T.words (chartFirstAreas f cars add laps)
            names = concat (drop 2 rows)
            once n = length (filter (== n) names) == 1
         in all ((== length (concat (take 1 rows))) . length) rows
              .&&. all (once . ("p" <>) . T.pack . show) [0 .. cars - 1]
              .&&. all (once . ("l" <>) . T.pack . show) [0 .. laps - 1]
              .&&. (length (filter (== "add") names) == fromEnum add)

    prop "marcar y desmarcar nunca deja ninguna, ni repite, ni desordena" $
      forAll (listOf (elements channelsInOrder)) $ \clicks ->
        let end = foldl (flip toggleChannel) channelsInOrder clicks
         in not (null end) && end == filter (`elem` end) channelsInOrder

    prop "repartir dentro del grupo de las filas da lo mismo que repartir entre todos" $ \(NonNegative s) ->
      all (\r ->
             let l = traceLayout r
                 sp = spanPiece (tlSpan l)
              in case grown s [tlTop l, sp, tlBottom l] of
                   [t, m, b] -> and (zipWith close (t : grown (m - tpBasis sp) (tlSpan l) ++ [b]) (grown s (layoutPieces r)))
                   _         -> False)
          [speed, three]

    it "la velocidad hasta la máxima redondeada a 50; el acelerador y el freno, fijos" $ do
      channelRange Speed [ref, other] `shouldBe` (0, 300)
      channelRange Speed [ref { ceTrace = [tp 0 0 310 1 0] }] `shouldBe` (0, 350)
      channelRange Speed [] `shouldBe` (0, 50)
      map (`channelRange` []) [Throttle, Brake] `shouldBe` [(0, 100), (0, 1)]

    it "la X de cada muestra en los cuatro ejes, y dónde acaba la vuelta" $ do
      traceXs AxisTime ref other `shouldBe` [0, 60, 110]
      traceXs AxisDistance ref other `shouldBe` [0, 2100, 4200]
      traceXs AxisFraction ref other `shouldSatisfy` nearAll [0, 0.5, 1]
      last (traceXs AxisSectors ref other) `shouldSatisfy` near 1
      axisEnd AxisTime ref other `shouldBe` 110
      traceXs AxisTime ref (other { ceTrace = [] }) `shouldBe` []
      traceXs AxisTime (ref { ceTrace = [] }) other `shouldBe` [0, 60, 110]
      traceXs AxisSectors (ref { ceTrace = [] }) other `shouldBe` []

    it "las fronteras de cada coche en el eje; en «Sectores», las de la referencia" $ do
      frontierXs AxisTime ref other `shouldBe` Just (35, 75)
      frontierXs AxisDistance ref other `shouldBe` Just (1300, 2900)
      fmap (\(a, b) -> nearAll [a, b] [0.30952380952380953, 0.6904761904761905])
        (frontierXs AxisFraction ref other) `shouldBe` Just True
      fmap (\(a, b) -> nearAll [a, b] [0.3, 0.7]) (frontierXs AxisSectors ref other) `shouldBe` Just True
      frontierXs AxisDistance ref (other { ceFrontiers = Nothing }) `shouldBe` Nothing

    it "la fila Δ en las fronteras de la referencia, y la X en porcentaje" $ do
      boundaryXs AxisTime ref `shouldBe` Just [0, 30, 70, 100]
      xPercent 200 50 `shouldBe` 25
      xPercent 0 50 `shouldBe` 0

    it "los rótulos: la velocidad con su rango, y el final del eje en su unidad" $ do
      channelCaption Speed (0, 300) `shouldBe` "km/h (0–300)"
      channelCaption Brake (0, 1) `shouldBe` "Freno"
      map (`axisEndLabel` 105.784) [AxisDistance, AxisFraction, AxisTime, AxisSectors]
        `shouldBe` ["106 m", "105.78", "105.8 s", "105.78"]

    it "el deslizable: solo números entre 60 y 250" $ do
      map readSamples ["60", "100", "250"] `shouldBe` [Just 60, Just 100, Just 250]
      map readSamples ["55", "255", "", "abc"] `shouldBe` replicate 4 Nothing
      samplesStart `shouldBe` 100

    it "la fila Δ en X dadas: las cuatro, o ninguna" $ do
      map (\(x, n, _) -> (x, n)) (frontierCellsAt [0, 30, 70, 100] [0, 0.1, 0.2, 0.3])
        `shouldBe` [(0, "Inicio"), (30, "S1"), (70, "S2"), (100, "S3")]
      frontierCellsAt [0, 50] [0, 0.1, 0.2, 0.3] `shouldBe` []
      frontierCells [0, 0.1, 0.2, 0.3] `shouldBe` frontierCellsAt (map (\(x, _, _) -> x) (frontierCells [0, 0.1, 0.2, 0.3])) [0, 0.1, 0.2, 0.3]

    it "la banda: un tramo por sector entre fronteras, con la Δ acumulada y lo que pasó dentro" $ do
      let deltas = [0, -0.014, 0.791, 0.634]
          pieces = sectorSpans (frontierCellsAt [0, 25.32, 58.81, 99.37] deltas) deltas
      map spName pieces `shouldBe` ["S1", "S2", "S3"]
      map spValue pieces `shouldBe` ["\8722\&0.014 s", "+0.791 s", "+0.634 s"]
      map spPace pieces `shouldBe` [SectorFaster, SectorSlower, SectorFaster]
      map spLeft pieces `shouldBe` [0, 25.32, 58.81]
      and (zipWith (\p w -> abs (spWidth p - w) < 1e-9) pieces [25.32, 33.49, 40.56]) `shouldBe` True

    it "la banda: ninguna sin las cuatro fronteras o sin los cuatro valores" $ do
      sectorSpans (frontierCellsAt [0, 30, 70, 100] [0, 0.1, 0.2, 0.3]) [0, 0.1] `shouldBe` []
      sectorSpans [] [0, 0.1, 0.2, 0.3] `shouldBe` []

    it "un sector empata si da 0.000 al milésimo, aunque la resta arrastre decimales" $ do
      map sectorPace [0, 0.0004, -0.0004] `shouldBe` replicate 3 SectorEven
      map sectorPace [0.001, -0.001] `shouldBe` [SectorSlower, SectorFaster]
      map spPace (sectorSpans (frontierCellsAt [0, 30, 70, 100] [0, 0.3, 0.1 + 0.2, 0.4]) [0, 0.3, 0.1 + 0.2, 0.4])
        `shouldBe` [SectorSlower, SectorEven, SectorSlower]

    it "la curva: X hasta la mayor y la Y en la fila del canal; el freno, en escalones" $ do
      tracePoints three Speed (0, 300) 100 [0, 50, 100] (ceTrace ref) `shouldBe` "0.0,69.0 300.0,19.0 600.0,44.0"
      tracePoints three Brake (0, 1) 100 [0, 50, 100] (ceTrace ref)
        `shouldBe` "0.0,202.0 300.0,202.0 300.0,182.0 600.0,182.0 600.0,202.0"
      tracePoints three Speed (0, 300) 100 [0, 50] (ceTrace ref) `shouldBe` ""
      tracePoints speed Speed (0, 300) 100 [0, 50, 100] (ceTrace ref) `shouldBe` "0.0,119.0 300.0,19.0 600.0,69.0"

    it "los vértices de la curva son los de su atributo, en números" $ do
      traceVertices three Speed (0, 300) 100 [0, 50, 100] (ceTrace ref)
        `shouldSatisfy` (\vs -> map fst vs == [0, 300, 600] && length vs == 3)
      length (traceVertices three Brake (0, 1) 100 [0, 50, 100] (ceTrace ref)) `shouldBe` 5
      traceVertices three Speed (0, 300) 100 [0, 50] (ceTrace ref) `shouldBe` []

  describe "Common.Blend" $ do
    let near a b = abs (a - b) < 1e-9
        dist (x1, y1) (x2, y2) = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
        unitLen (tx, ty) = sqrt (tx * tx + ty * ty)
        marksOf o = case o of
          Marks ms -> ms
          Dashed _ -> []
        -- Una recta de largo @l@ que sale de @(x, y)@ con el ángulo @a@.
        straight (x, y) a l = [(x, y), (x + l * cos a, y + l * sin a)]
        genLine = do
          x <- choose (-500, 500)
          y <- choose (-500, 500)
          a <- choose (0, 2 * pi)
          l <- choose (0.5, 900)
          pure (straight (x, y) a l, l)
        genPoly = do
          n <- choose (2, 8)
          vectorOf n ((,) <$> choose (0, 600) <*> choose (0, 400))
        polyLen ps = sum (zipWith dist ps (drop 1 ps))
    it "tres mezclas, en orden; arranca en tramos y cada clave vuelve a la suya" $ do
      blendsInOrder `shouldBe` [Tramos, Barbero, Espiga]
      defaultBlend `shouldBe` Tramos
      map (blendFromKey . blendKey) blendsInOrder `shouldBe` map Just blendsInOrder
      blendFromKey "trenza" `shouldBe` Nothing

    it "al abrir, la mezcla guardada; sin nada o con una clave que no es de ninguna, tramos" $ do
      blendStoreKey `shouldBe` "dashboardF1.mezcla"
      map (blendOnOpen . Just . blendKey) blendsInOrder `shouldBe` blendsInOrder
      blendOnOpen Nothing `shouldBe` Tramos
      blendOnOpen (Just "trenza") `shouldBe` Tramos
      blendOnOpen (Just "Barbero") `shouldBe` Tramos

    it "toPixels: las esquinas del viewBox caen en las de la caja, y el centro en el centro" $ do
      let vb = (0, 19, 600, 100)
      toPixels vb (300, 50) (0, 19) `shouldBe` (0, 0)
      toPixels vb (300, 50) (600, 119) `shouldBe` (300, 50)
      toPixels vb (300, 50) (300, 69) `shouldBe` (150, 25)

    it "las medidas de la sesión 167: 3,5 px de grosor, tramos de 6 px, una marca cada 14 px" $ do
      (lineWidth, dashLength, markPeriod) `shouldBe` (3.5, 6, 14)
      blendOverlay Tramos [(0, 0), (100, 0)] `shouldBe` Dashed 6

    prop "en una recta de cualquier dirección, las marcas caen cada 14 px de largo, ni en subida ni en llano miden distinto" $
      forAll genLine $ \(ps, l) ->
        let at = map fst (pointsAlong markPeriod ps)
         in length at === ceiling (l / markPeriod) .&&. and (zipWith (\p q -> abs (dist p q - markPeriod) < 1e-6) at (drop 1 at))

    prop "en una polilínea, tantas marcas como 14 px caben en su largo, y cada dirección es unitaria" $
      forAll genPoly $ \ps ->
        let along = pointsAlong markPeriod ps
            l = polyLen ps
         in l > 1e-6 ==>
              (length along === ceiling (l / markPeriod - 1e-9) .&&. all (\(_, t) -> abs (unitLen t - 1) < 1e-9) along)

    it "la primera marca va en el principio; un tramo de largo cero no cuenta; sin largo o sin periodo, ninguna" $ do
      pointsAlong 14 [(0, 0), (0, 0), (30, 0)] `shouldBe` [((0, 0), (1, 0)), ((14, 0), (1, 0)), ((28, 0), (1, 0))]
      pointsAlong 14 [(0, 0), (10, 0), (10, 10)] `shouldBe` [((0, 0), (1, 0)), ((10, 4), (0, 1))]
      pointsAlong 14 [(5, 5)] `shouldBe` []
      pointsAlong 0 [(0, 0), (30, 0)] `shouldBe` []

    it "el barbero: una raya por marca, de borde a borde, centrada en la línea e inclinada 40° respecto a la perpendicular" $ do
      let ms = marksOf (blendOverlay Barbero [(0, 0), (30, 0)])
          tilt = 40 * pi / 180
      length ms `shouldBe` 3
      case ms of
        Mark [(ax, ay), (bx, by)] w : _ -> do
          near ((ax + bx) / 2) 0 `shouldBe` True
          near ((ay + by) / 2) 0 `shouldBe` True
          near (abs (atan2 (ax - bx) (ay - by))) tilt `shouldBe` True
          near w (7 * cos tilt) `shouldBe` True
        _ -> expectationFailure "la raya no son dos puntos"

    it "la espiga: una uve por marca, con la punta hacia donde avanza la línea" $ do
      let ms = marksOf (blendOverlay Espiga [(0, 0), (30, 0)])
      length ms `shouldBe` 3
      case ms of
        Mark [(lx, ly), (px, py), (rx, ry)] w : _ -> do
          (near px 3.15, near py 0, near lx (-3.15), near rx (-3.15)) `shouldBe` (True, True, True, True)
          (near ly 3.5, near ry (-3.5)) `shouldBe` (True, True)
          near w 4.2 `shouldBe` True
        _ -> expectationFailure "la uve no son tres puntos"

    it "el atributo points, en px con dos decimales" $
      pointsAttr [(0, 0), (12.346, 6)] `shouldBe` "0.00,0.00 12.35,6.00"

  describe "Common.Pair" $ do
    let lapCard = rectNamed "lap" LapComparison (0, 0, 60, 90)
        tyres   = rectNamed "tyres" TyreStrategy (60, 0, 60, 85)
        lt      = CardPair (WidgetId "lap") (WidgetId "tyres")
        dims w  = (wcX w, wcY w, wcW w, wcH w)

    it "lado a lado con solape vertical: Beside" $
      junctionOf lapCard tyres `shouldBe` Just Beside

    it "una sobre otra con solape horizontal: Above" $
      junctionOf (rect TyreStrategy (60, 0, 60, 60)) (rect TyreStrategy (60, 60, 60, 60))
        `shouldBe` Just Above

    it "separadas 5 u: Nothing" $
      junctionOf lapCard (rect TyreStrategy (65, 0, 55, 85)) `shouldBe` Nothing

    it "tocarse solo por una esquina: Nothing" $
      junctionOf lapCard (rect TyreStrategy (60, 90, 60, 30)) `shouldBe` Nothing

    it "mover la junta +10: anchos 70 y 50, altos 90 y 85 sin tocar" $
      fmap (map dims) (moveJunction [lapCard, tyres] [lt] lt 10)
        `shouldBe` Just [(0, 0, 70, 90), (70, 0, 50, 85)]

    it "dejar Lap Comparison por debajo de 25 de ancho: Nothing" $
      moveJunction [lapCard, tyres] [lt] lt (-40) `shouldBe` Nothing

    it "keepPaired deshace la que deja de tocarse al estrecharla" $
      keepPaired [lapCard { wcW = 50 }, tyres] [lt] `shouldBe` []

    it "keepPaired conserva la que sigue tocándose" $
      keepPaired [lapCard, tyres] [lt] `shouldBe` [lt]

    describe "una columna de dos emparejada con otra tarjeta" $ do
      let left   = rectNamed "left" TyreStrategy (0, 0, 60, 120)
          top    = rectNamed "top" TyreStrategy (60, 0, 60, 60)
          bottom = rectNamed "bottom" TyreStrategy (60, 60, 60, 60)
          inner  = CardPair (WidgetId "top") (WidgetId "bottom")
          lTop   = CardPair (WidgetId "left") (WidgetId "top")
          lBot   = CardPair (WidgetId "bottom") (WidgetId "left")
          pairs  = [lTop, inner, lBot]

      it "mover la junta interna de la columna no toca la de la izquierda" $
        fmap (map dims) (moveJunction [left, top, bottom] pairs inner 10)
          `shouldBe` Just [(0, 0, 60, 120), (60, 0, 60, 70), (60, 70, 60, 50)]

      it "mover su costado mueve las dos de la columna, alineadas" $
        fmap (map dims) (moveJunction [left, top, bottom] pairs lTop (-10))
          `shouldBe` Just [(0, 0, 50, 120), (50, 0, 70, 60), (50, 60, 70, 60)]

      it "sin el emparejado interno no hay columna: mover un costado encima la otra" $
        moveJunction [left, top, bottom] [lTop, lBot] lTop 10 `shouldBe` Nothing

      it "al emparejar, la de al lado toma el alto de la columna" $
        fmap (map dims) (alignColumns [left { wcH = 110 }, top, bottom] pairs)
          `shouldBe` Just [(0, 0, 60, 120), (60, 0, 60, 60), (60, 60, 60, 60)]

      it "al estirar la de abajo, la de al lado la sigue" $
        fmap (map dims) (alignColumns [left, top, bottom { wcH = 70 }] pairs)
          `shouldBe` Just [(0, 0, 60, 130), (60, 0, 60, 60), (60, 60, 60, 70)]

      it "sin columna, alinear deja el layout tal cual" $
        alignColumns [left { wcH = 110 }, top, bottom] [lTop, lBot]
          `shouldBe` Just [left { wcH = 110 }, top, bottom]

      it "alinear que encimaría una tercera: Nothing" $
        alignColumns
          [left, top, bottom { wcH = 70 }, rectNamed "c" TyreStrategy (0, 120, 60, 30)]
          pairs
          `shouldBe` Nothing

      it "mover un costado que despega una tercera que la toca: Nothing" $
        moveJunction [left, top, bottom] [lTop] lTop (-10) `shouldBe` Nothing

      it "una tercera que sigue tocando, sin encimarse, no frena" $
        fmap (map dims)
          (moveJunction
             [left, top, bottom, rectNamed "d" TyreStrategy (0, 120, 120, 20)]
             pairs lTop 10)
          `shouldBe` Just
            [ (0, 0, 70, 120), (70, 0, 50, 60), (70, 60, 50, 60), (0, 120, 120, 20) ]

      it "el par se normaliza: el orden de los ids no importa" $ do
        CardPair (WidgetId "top") (WidgetId "bottom") `shouldBe` inner
        moveJunction [left, top, bottom] pairs (CardPair (WidgetId "bottom") (WidgetId "top")) 10
          `shouldBe` moveJunction [left, top, bottom] pairs inner 10

      describe "una tarjeta ya bajo su mínimo" $ do
        let top'    = top { wcH = 65 }
            weather = rectNamed "bottom" TrackWeather (60, 65, 60, 55)
            ws      = [left, top', weather]

        it "crecer sin llegar al mínimo se acepta" $
          fmap (map dims) (moveJunction ws pairs inner (-3))
            `shouldBe` Just [(0, 0, 60, 120), (60, 0, 60, 62), (60, 62, 60, 58)]

        it "encoger más: Nothing" $
          moveJunction ws pairs inner 1 `shouldBe` Nothing

  describe "Common.Group" $ do
    let grp i ds s = CardGroup (GroupId i) i ds s
        lec = grp "leclerc" ["LEC"] Nothing
        nor = grp "norris" ["NOR"] Nothing
        ver = grp "verstappen" ["VER"] Nothing
        p1  = grp "contra-p1" [] (Just "FP1")
        vegasQ = SessionKey 2026 21 Qualifying
        card gs = (rectNamed "lap-comparison" LapComparison (0, 0, 60, 60)) { widgetGroups = map GroupId gs }
        layoutWith gs = Layout (LayoutId "prueba") [] gs
        siglas = ["LEC", "NOR", "VER", "HAM", "PIA", "RUS", "ALO", "SAI"]
        genDrivers = do
          n <- choose (0, 6)
          nub <$> vectorOf n (elements siglas)
        genGroups = do
          n <- choose (0, 4)
          vectorOf n (grp "g" <$> genDrivers <*> pure Nothing)
    it "los grupos de la tarjeta, en su orden; un id desconocido no cuenta y uno repetido, una vez" $ do
      let l = layoutWith [lec, nor, p1]
      map groupId (cardGroups l (card ["norris", "fantasma", "leclerc", "norris"]))
        `shouldBe` [GroupId "norris", GroupId "leclerc"]
      cardGroups l (card []) `shouldBe` []

    it "destacar se suma y las sesiones también, sin repetir (h, i)" $ do
      highlightedDrivers [lec, nor, grp "otro" ["NOR", "VER"] Nothing] `shouldBe` ["LEC", "NOR", "VER"]
      addedSessions (Just vegasQ) [] [lec, p1, p1] `shouldBe` [SessionKey 2026 21 Practice1]
      highlightedDrivers [p1] `shouldBe` []

    it "la sesión de un grupo: relativa toma el GP que se ve, fija se queda; la que se ve no se suma (f)" $ do
      let fija = grp "f" [] (Just "2025-21-Q")
          rara = grp "r" [] (Just "P1")
          mismaQ = grp "q" [] (Just "Q")
      addedSessions (Just (SessionKey 2026 22 Qualifying)) [] [p1] `shouldBe` [SessionKey 2026 22 Practice1]
      addedSessions (Just vegasQ) [] [fija, p1] `shouldBe` [SessionKey 2025 21 Qualifying, SessionKey 2026 21 Practice1]
      addedSessions Nothing [] [p1, fija] `shouldBe` [SessionKey 2025 21 Qualifying]
      addedSessions (Just vegasQ) [] [mismaQ, rara] `shouldBe` []
      map (fmap renderGroupSession . readGroupSession) ["FP1", "2026-21-FP1", "P1"]
        `shouldBe` [Just "FP1", Just "2026-21-FP1", Nothing]

    it "la Best Lap en cada sesión sumada: la del piloto, en su orden, y si es la más rápida de esa sesión (z), (aa)" $ do
      let at d best = emptyLiveRow {ltDriver = d, ltBestLap = best}
          kp1 = SessionKey 2026 21 Practice1
          q25 = SessionKey 2025 21 Qualifying
          added = [(kp1, [at "NOR" "1:34.000", at "LEC" "1:32.900"]), (q25, [at "PIA" "1:33.151", at "LEC" "1:32.100"])]
      bestPerSession added (at "LEC" "1:33.302") `shouldBe` [(kp1, Just ("1:32.900", True)), (q25, Just ("1:32.100", True))]
      bestPerSession added (at "NOR" "1:33.000") `shouldBe` [(kp1, Just ("1:34.000", False)), (q25, Nothing)]
      bestPerSession added (at "PIA" "1:33.151") `shouldBe` [(kp1, Nothing), (q25, Just ("1:33.151", False))]
      bestPerSession [(kp1, [at "VER" "-", at "LEC" "1:35.000"])] (at "VER" "") `shouldBe` [(kp1, Nothing)]
      bestPerSession [(kp1, [at "LEC" "1:33.000", at "NOR" "1:33.000"])] (at "NOR" "")
        `shouldBe` [(kp1, Just ("1:33.000", True))]
      bestPerSession [] (at "LEC" "1:33.302") `shouldBe` []

    it "la etiqueta de la sesión de una cifra: su código, y el año si es de otro (n)" $ do
      map (fromTag vegasQ) [vegasQ, SessionKey 2026 21 Practice1, SessionKey 2025 21 Qualifying]
        `shouldBe` ["Q", "P1", "Q 2025"]

    it "otra temporada: se lee y se escribe; N años antes o un año, sin ceros ni años de dos cifras (t); el 2.º del año (ab)" $ do
      map (fmap renderGroupSession . readGroupSession) ["Q@-1", "FP1@2025", "Q@-0", "Q@25", "Q@x", "Q@", "X@-1"]
        `shouldBe` [Just "Q@-1", Just "FP1@2025", Nothing, Nothing, Nothing, Nothing, Nothing]
      readGroupSession "Q@-3" `shouldBe` Just (OtherSeason (YearsBack 3) 1 Qualifying)
      map (fmap renderGroupSession . readGroupSession) ["R@2021#2", "Q@-5#2", "Q@2021#1", "Q@2021#", "Q@2021#x", "Q@2021#2#3"]
        `shouldBe` [Just "R@2021#2", Just "Q@-5#2", Nothing, Nothing, Nothing, Nothing]
      readGroupSession "R@2021#2" `shouldBe` Just (OtherSeason (InYear 2021) 2 Race)

    it "otra temporada: el gran premio de ese año en el mismo circuito; si no se corrió, nada (t); el 1.º o el 2.º (ab)" $ do
      let other p k c = grp "o" [] (Just (renderGroupSession (OtherSeason p k c)))
          vegas = [CircuitRound 2025 22 "", CircuitRound 2024 22 "", CircuitRound 2023 21 ""]
          austria = [CircuitRound 2021 9 "Austrian Grand Prix", CircuitRound 2021 8 "Styrian Grand Prix"]
          spielbergR = SessionKey 2026 11 Race
      addedSessions (Just vegasQ) vegas [other (YearsBack 1) 1 Qualifying] `shouldBe` [SessionKey 2025 22 Qualifying]
      addedSessions (Just vegasQ) vegas [other (InYear 2023) 1 Practice1] `shouldBe` [SessionKey 2023 21 Practice1]
      addedSessions (Just vegasQ) vegas [other (YearsBack 4) 1 Qualifying] `shouldBe` []
      addedSessions (Just vegasQ) vegas [other (InYear 2026) 1 Qualifying] `shouldBe` []
      addedSessions (Just vegasQ) vegas [other (InYear 2026) 1 Practice1] `shouldBe` [SessionKey 2026 21 Practice1]
      addedSessions (Just spielbergR) austria [other (InYear 2021) 1 Race] `shouldBe` [SessionKey 2021 8 Race]
      addedSessions (Just spielbergR) austria [other (YearsBack 5) 2 Race] `shouldBe` [SessionKey 2021 9 Race]
      addedSessions (Just vegasQ) vegas [other (YearsBack 1) 2 Qualifying] `shouldBe` [SessionKey 2025 22 Qualifying]
      addedSessions Nothing vegas [other (YearsBack 1) 1 Qualifying] `shouldBe` []

    it "otra temporada: el nombre, la etiqueta, el desplegable y su pista (x); dos GP el mismo año, dos entradas (ab)" $ do
      autoName 2026 id (const "Las Vegas") ["LEC"] (Just (OtherSeason (YearsBack 1) 1 Qualifying))
        `shouldBe` "LEC contra Q, 1 año antes"
      autoName 2026 id (const "Las Vegas") [] (Just (OtherSeason (InYear 2025) 1 Practice1)) `shouldBe` "Contra P1 2025"
      map (sessionTag (Just 2026)) [OtherSeason (YearsBack 2) 1 Qualifying, OtherSeason (InYear 2025) 1 Race]
        `shouldBe` ["Q 2024", "R 2025"]
      sessionTag Nothing (OtherSeason (YearsBack 2) 1 Qualifying) `shouldBe` "Q −2"
      let vegas = [CircuitRound 2025 22 "", CircuitRound 2024 22 "", CircuitRound 2023 21 ""]
          opts = seasonOptions "Las Vegas" 2026 vegas
      length opts `shouldBe` 1 + 5 + 8
      map (\o -> (soLabel o, soOpen o)) (take 2 opts ++ take 1 (drop 4 opts) ++ take 1 (drop 6 opts) ++ take 1 (drop 9 opts))
        `shouldBe` [ ("Esta temporada", True), ("1 año antes", True), ("4 años antes · aquí no se corrió", True)
                   , ("Las Vegas 2025", True), ("Las Vegas 2022 · no se corrió", False) ]
      map soPick (take 2 opts ++ drop 13 opts) `shouldBe` [Nothing, Just (YearsBack 1, 1), Just (InYear 2018, 1)]
      seasonHint "Las Vegas" 2026 vegas (YearsBack 1, 1)
        `shouldBe` "De este circuito, Las Vegas 2025. Viendo otro circuito, la de ese circuito 1 año antes."
      seasonHint "Las Vegas" 2026 vegas (InYear 2021, 1)
        `shouldBe` "Las Vegas 2021: no se corrió. Mientras se vea Las Vegas, el grupo no suma nada; viendo otro circuito, la de ese circuito en 2021 sí se corrió."
      let austria = [CircuitRound 2021 9 "Austrian Grand Prix", CircuitRound 2021 8 "Styrian Grand Prix", CircuitRound 2022 11 ""]
          dobles = seasonOptions "Spielberg" 2026 austria
      length dobles `shouldBe` 1 + 6 + 9
      [(soLabel o, soPick o) | o <- dobles, "2021" `T.isInfixOf` soLabel o || "5 años" `T.isPrefixOf` soLabel o]
        `shouldBe` [ ("5 años antes · Styrian Grand Prix", Just (YearsBack 5, 1)), ("5 años antes · Austrian Grand Prix", Just (YearsBack 5, 2))
                   , ("2021 · Styrian Grand Prix", Just (InYear 2021, 1)), ("2021 · Austrian Grand Prix", Just (InYear 2021, 2)) ]
      seasonHint "Spielberg" 2026 austria (InYear 2021, 2)
        `shouldBe` "De este circuito, Austrian Grand Prix 2021. Viendo otro circuito, la de ese circuito en 2021."
      gpLabel 2 (CircuitRound 2021 9 "") `shouldBe` "el 2.º"

    it "el mismo circuito en otros años: por circuitId, del más nuevo al más viejo; Sakhir 2020 aparte (t, v); con su nombre (ab)" $ do
      let years = [ (2026, [(21, "vegas", "Las Vegas Grand Prix"), (16, "sepang", "")]), (2025, [(4, "bahrain", ""), (22, "vegas", "Las Vegas Grand Prix")])
                  , (2020, [(4, "silverstone", "British Grand Prix"), (5, "silverstone", "70th Anniversary Grand Prix"), (15, "bahrain", ""), (16, "bahrain", "")])
                  , (2021, [(1, "bahrain", ""), (10, "silverstone", "")]), (2015, [(2, "sepang", "")]) ]
      sameCircuit (2026, 21) years `shouldBe` [CircuitRound 2025 22 "Las Vegas Grand Prix"]
      sameCircuit (2021, 10) years `shouldBe` [CircuitRound 2020 4 "British Grand Prix", CircuitRound 2020 5 "70th Anniversary Grand Prix"]
      sameCircuit (2025, 4) years `shouldBe` [CircuitRound 2021 1 "", CircuitRound 2020 15 ""]
      sameCircuit (2020, 16) years `shouldBe` []
      sameCircuit (2026, 16) years `shouldBe` [CircuitRound 2015 2 ""]
      sameCircuit (2026, 99) years `shouldBe` []

    it "el nombre automático: hasta dos apellidos, después siglas; contra la sesión, de qué GP y de qué año (g)" $ do
      let apellido c = fromMaybe c (lookup c [("LEC", "Leclerc"), ("NOR", "Norris"), ("PIA", "Piastri")])
          gp _ = "Las Vegas"
          nombre = autoName 2026 apellido gp
      nombre ["LEC"] Nothing `shouldBe` "Leclerc"
      nombre ["LEC", "NOR"] Nothing `shouldBe` "Leclerc y Norris"
      nombre ["LEC", "NOR", "PIA"] Nothing `shouldBe` "LEC, NOR y PIA"
      nombre [] (Just (RelativeSession Practice1)) `shouldBe` "Contra P1"
      nombre ["LEC"] (Just (RelativeSession Practice1)) `shouldBe` "Leclerc contra P1"
      nombre ["LEC", "NOR"] (Just (RelativeSession Practice1)) `shouldBe` "Leclerc y Norris contra P1"
      nombre [] (Just (FixedSession (SessionKey 2026 21 Practice1))) `shouldBe` "Contra P1 de Las Vegas"
      nombre ["LEC"] (Just (FixedSession (SessionKey 2025 21 Qualifying))) `shouldBe` "Leclerc contra Q de Las Vegas 2025"
      nombre [] Nothing `shouldBe` "Grupo"

    it "un nombre repetido lleva el primer número libre desde el 2 (ae)" $ do
      uniqueName ["Norris"] "Leclerc" `shouldBe` "Leclerc"
      uniqueName ["Leclerc"] "Leclerc" `shouldBe` "Leclerc 2"
      uniqueName ["Leclerc", "Leclerc 2", "Leclerc 4"] "Leclerc" `shouldBe` "Leclerc 3"

    it "propiedad: el nombre único no está tomado y empieza por el pedido" $
      forAll ((,) <$> listOf (elements ["A", "A 2", "A 3", "B"]) <*> elements ["A", "B", "C"]) $ \(taken, n) ->
        let u = uniqueName taken n in u `notElem` taken && n `T.isPrefixOf` u

    it "LEC contra NOR: el grupo Verstappen añade a VER; el de Leclerc o el de Norris no añade nada (u)" $ do
      comparisonPick ["LEC", "NOR"] [ver] [] `shouldBe` ComparisonPick ["LEC", "NOR", "VER"] ["VER"] [] []
      comparisonPick ["LEC", "NOR"] [lec] [] `shouldBe` ComparisonPick ["LEC", "NOR"] [] [] []
      comparisonPick ["LEC", "NOR"] [nor, p1] [] `shouldBe` ComparisonPick ["LEC", "NOR"] [] [] []

    it "al pasarse de 5, los de la tarjeta se quedan y los de los grupos entran por su orden; el que no cabe se dice (p)" $
      comparisonPick ["LEC", "NOR"] [grp "a" ["VER", "PIA"] Nothing, grp "b" ["RUS", "HAM"] Nothing] []
        `shouldBe` ComparisonPick ["LEC", "NOR", "VER", "PIA", "RUS"] ["VER", "PIA", "RUS"] [] [("HAM", ByGroup)]

    it "propiedad: la tarjeta va delante entera, nada se repite, el tope solo lo pasa la tarjeta y nada se pierde" $
      forAll ((,) <$> genDrivers <*> genGroups) $ \(own, gs) ->
        let ComparisonPick shown grouped _ out = comparisonPick own gs []
        in take (length own) shown == own
             && shown == own ++ grouped
             && nub shown == shown
             && length shown <= max comparisonLimit (length own)
             && grouped ++ map fst out == filter (`notElem` own) (highlightedDrivers gs)

    it "el atajo entra después de los grupos y se marca «destacado» (2026-11-24 (l))" $ do
      let p = comparisonPick ["LEC", "NOR"] [grp "h" ["HAM"] Nothing] ["VER"]
      pickShown p `shouldBe` ["LEC", "NOR", "HAM", "VER"]
      pickMarked p `shouldBe` ["VER"]

    it "con la tarjeta de 4 y un grupo, el del atajo no cabe y se dice «destacado» (2026-11-25 (l))" $
      comparisonPick ["LEC", "NOR", "PIA", "RUS"] [grp "h" ["HAM"] Nothing] ["VER"]
        `shouldBe` ComparisonPick ["LEC", "NOR", "PIA", "RUS", "HAM"] ["HAM"] [] [("VER", ByShortcut)]

    it "el atajo con un piloto de la tarjeta no cambia nada" $
      comparisonPick ["LEC", "NOR"] [grp "h" ["HAM"] Nothing] ["LEC"]
        `shouldBe` comparisonPick ["LEC", "NOR"] [grp "h" ["HAM"] Nothing] []

    it "un piloto en un grupo y en el atajo cuenta como del grupo" $
      comparisonPick ["LEC", "NOR"] [ver] ["VER"] `shouldBe` ComparisonPick ["LEC", "NOR", "VER"] ["VER"] [] []

    -- Editar los grupos desde la fila de una tarjeta (2026-11-21 (f), (i)).
    let live    = rectNamed "live-timing" LiveTiming (0, 0, 60, 60)
        lap     = rectNamed "lap-comparison" LapComparison (60, 0, 60, 60)
        inGroups gs w = w { widgetGroups = map GroupId gs }
        cards   = [inGroups ["leclerc"] live, inGroups ["leclerc", "contra-p1"] lap]
        start   = ([lec, p1], cards)
        edit w e = applyGroupEdit (WidgetId w) e
        members (_, ws) = [(i, gs) | WidgetConfig { widgetId = WidgetId i, widgetGroups = gs } <- ws]
        draft n ds s = GroupDraft n ds s
    it "meter y sacar tocan solo esa tarjeta; meter no repite, y sacar deja el grupo aunque se quede vacío" $ do
      members (edit "live-timing" (JoinGroup (GroupId "contra-p1")) start)
        `shouldBe` [("live-timing", map GroupId ["leclerc", "contra-p1"]), ("lap-comparison", map GroupId ["leclerc", "contra-p1"])]
      edit "lap-comparison" (JoinGroup (GroupId "leclerc")) start `shouldBe` start
      let out = edit "lap-comparison" (LeaveGroup (GroupId "contra-p1")) start
      members out `shouldBe` [("live-timing", [GroupId "leclerc"]), ("lap-comparison", [GroupId "leclerc"])]
      fst out `shouldBe` [lec, p1]

    it "un grupo nuevo: el primer id libre, al final, con la tarjeta dentro y un nombre que no se repite" $ do
      freshGroupId [] `shouldBe` GroupId "g1"
      freshGroupId [grp "g1" [] Nothing, grp "g3" [] Nothing] `shouldBe` GroupId "g2"
      let (gs, ws) = edit "live-timing" (NewGroup (draft "leclerc" ["LEC", "NOR"] (Just (RelativeSession Practice2)))) start
      gs `shouldBe` [lec, p1, CardGroup (GroupId "g1") "leclerc 2" ["LEC", "NOR"] (Just "FP2")]
      members (gs, ws) `shouldBe` [("live-timing", map GroupId ["leclerc", "g1"]), ("lap-comparison", map GroupId ["leclerc", "contra-p1"])]

    it "editar cambia el grupo en su sitio, con sus tarjetas; su propio nombre no cuenta como tomado" $ do
      let (gs, ws) = edit "live-timing" (ChangeGroup (GroupId "leclerc") (draft "leclerc" ["LEC", "HAM"] (Just (FixedSession vegasQ)))) start
      gs `shouldBe` [grp "leclerc" ["LEC", "HAM"] (Just "2026-21-Q"), p1]
      ws `shouldBe` cards
      fst (edit "live-timing" (ChangeGroup (GroupId "leclerc") (draft "contra-p1" ["LEC"] Nothing)) start)
        `shouldBe` [CardGroup (GroupId "leclerc") "contra-p1 2" ["LEC"] Nothing, p1]

    it "borrar lo quita de la lista y de todas las tarjetas" $
      edit "live-timing" (DeleteGroup (GroupId "leclerc")) start
        `shouldBe` ([p1], [inGroups [] live, inGroups ["contra-p1"] lap])

    it "un grupo que no está, o un formulario que no fija nada, no cambian nada" $
      map (\e -> edit "live-timing" e start)
          [ JoinGroup (GroupId "fantasma"), LeaveGroup (GroupId "fantasma"), DeleteGroup (GroupId "fantasma")
          , NewGroup (draft "Grupo" [] Nothing), ChangeGroup (GroupId "leclerc") (draft "x" [] Nothing)
          , ChangeGroup (GroupId "fantasma") (draft "x" ["LEC"] Nothing)
          ]
        `shouldBe` replicate 6 start

    it "el formulario: listo con un piloto o una sesión; arranca de lo que fija el grupo; el nombre vacío es el automático" $ do
      map draftReady [draft "a" [] Nothing, draft "a" ["LEC"] Nothing, draft "a" [] (Just (RelativeSession Race))]
        `shouldBe` [False, True, True]
      groupDraft p1 `shouldBe` draft "contra-p1" [] (Just (RelativeSession Practice1))
      groupDraft (grp "r" [] (Just "P1")) `shouldBe` draft "r" [] Nothing
      fst (edit "live-timing" (ChangeGroup (GroupId "contra-p1") (groupDraft p1)) start) `shouldBe` [lec, p1]
      map (chosenName "Leclerc") ["", "   ", " Mi grupo "] `shouldBe` ["Leclerc", "Leclerc", "Mi grupo"]

    it "en cuántas tarjetas está un grupo, y cómo se dice" $ do
      map (\g -> cardsInGroup (GroupId g) cards) ["leclerc", "contra-p1", "fantasma"] `shouldBe` [2, 1, 0]
      map cardCountText [0, 1, 3] `shouldBe` ["0 tarjetas", "1 tarjeta", "3 tarjetas"]

    it "propiedad: tras cualquier serie de cambios, ids y nombres únicos y cada tarjeta solo en grupos que existen, sin repetir" $
      let genEdit = do
            g <- GroupId <$> elements ["leclerc", "contra-p1", "g1", "g2", "fantasma"]
            w <- elements ["live-timing", "lap-comparison"]
            d <- draft <$> elements ["Leclerc", "Contra P1", "leclerc", ""] <*> genDrivers
                   <*> elements [Nothing, Just (RelativeSession Practice1)]
            e <- elements [JoinGroup g, LeaveGroup g, NewGroup d, ChangeGroup g d, DeleteGroup g]
            pure (w, e)
      in forAll (listOf genEdit) $ \es ->
           let (gs, ws) = foldl (\acc (w, e) -> edit w e acc) start es
               ids = map groupId gs
           in nub ids == ids
                && nub (map groupName gs) == map groupName gs
                && all (\w -> all (`elem` ids) (widgetGroups w) && nub (widgetGroups w) == widgetGroups w) ws

    it "los botones de la sesión: las del GP que se ve, y se eligen las ya empezadas que no son la que se ve (f)" $ do
      let ses c t = SeasonSession (SessionKey 2026 21 c) t
          vegas = SeasonRace 21 "Las Vegas Grand Prix" [ses Practice1 100, ses Practice2 200, ses Practice3 300, ses Qualifying 400, ses Race 500]
          qatar = SeasonRace 22 "Qatar Grand Prix" [SeasonSession (SessionKey 2026 22 Practice1) 900]
          choices now v = [(choiceCode c, choiceOpen c) | c <- sessionChoices now [qatar, vegas] v]
      choices 450 (Just vegasQ)
        `shouldBe` [(Practice1, True), (Practice2, True), (Practice3, True), (Qualifying, False), (Race, False)]
      choices 500 (Just vegasQ) `shouldBe` [(Practice1, True), (Practice2, True), (Practice3, True), (Qualifying, False), (Race, True)]
      choices 450 Nothing `shouldBe` []
      choices 450 (Just (SessionKey 2025 21 Qualifying)) `shouldBe` []
      choicesHint (Just vegasQ) (sessionChoices 450 [vegas] (Just vegasQ))
        `shouldBe` "Las de este GP. La Q es la que ya se ve; la R aún no se ha corrido."
      choicesHint (Just (SessionKey 2026 21 Practice1)) (sessionChoices 150 [vegas] (Just (SessionKey 2026 21 Practice1)))
        `shouldBe` "Las de este GP. La FP1 es la que ya se ve; la FP2, la FP3, la Q y la R aún no se han corrido."
      choicesHint (Just (SessionKey 2026 21 Race)) (sessionChoices 600 [vegas] (Just (SessionKey 2026 21 Race)))
        `shouldBe` "Las de este GP. La R es la que ya se ve."
      choicesHint Nothing [] `shouldBe` "Sin el calendario del GP que se ve no hay sesiones que sumar."

    it "la fila «Otros»: los de la sesión que no están entre los 22, y los que el grupo ya fija (f)" $ do
      otherDrivers [] ["LEC", "ARO", "33", "NOR", "ARO", ""] `shouldBe` ["ARO"]
      otherDrivers ["XYZ", "LEC", "ARO"] ["ARO", "VER"] `shouldBe` ["ARO", "XYZ"]
      otherDrivers [] ["LEC", "NOR"] `shouldBe` []

    it "un nombre es el automático tal cual o con su número; uno escrito, no" $
      map (isAutoName "Leclerc") ["Leclerc", "Leclerc 2", "Leclerc 12", "Leclerc y Norris", "Leclerc ", "Mi grupo", "Leclerc 2b"]
        `shouldBe` [True, True, True, False, False, False, False]

    it "la etiqueta de sesión y el nombre corto del GP, como en el nombre del grupo (g, o)" $ do
      map (sessionTag (Just 2026)) [RelativeSession Practice1, RelativeSession Race, FixedSession (SessionKey 2025 3 SprintQualifying)]
        `shouldBe` ["P1", "R", "SQ"]
      map gpShortName ["Las Vegas Grand Prix", "Qatar Grand Prix", "Gran Premio"] `shouldBe` ["Las Vegas", "Qatar", "Gran Premio"]

  describe "Common.Pilots" $ do
    it "el destaque de una fila: el equipo al 10 % de fondo, y 3 px del equipo y 3 del casco en el borde (v)" $ do
      highlightFill "LEC" `shouldBe` "background-color:rgba(237,17,49,0.1)"
      highlightEdge "LEC" `shouldBe` "box-shadow:inset 3px 0 0 #ed1131,inset 6px 0 0 #ffffff"
      highlightFill "NOR" `shouldBe` "background-color:rgba(244,118,0,0.1)"
      highlightFill "16" `shouldBe` "background-color:rgba(125,130,140,0.1)"
      highlightEdge "16" `shouldBe` "box-shadow:inset 3px 0 0 #7d828c,inset 6px 0 0 #7d828c"

    it "los equipos por su nombre, con sus dos pilotos, en el orden de la tabla" $ do
      length pilotTeams `shouldBe` 11
      concatMap snd pilotTeams `shouldBe` map fst pilotTable
      filter ((/= 2) . length . snd) pilotTeams `shouldBe` []
      lookup "Haas" pilotTeams `shouldBe` Just ["BEA", "CAM"]

    it "inksOr: la pareja de la tabla, o una sola tinta para quien no está" $ do
      inksOr "#e10600" "LEC" `shouldBe` Inks "#ed1131" "#ffffff"
      inksOr "#e10600" "16" `shouldBe` Inks "#e10600" "#e10600"

    let codes = map fst pilotTable
        inks = map snd pilotTable
        isHex t = T.length t == 7 && T.head t == '#' && T.all (`elem` ("0123456789abcdef" :: String)) (T.drop 1 t)
        swapped (Inks a b) = Inks b a
    it "los 22 de 2026, sin repetir siglas; OCO ya no corre y CAM va en Haas" $ do
      length pilotTable `shouldBe` 22
      length (nub codes) `shouldBe` 22
      pilotInks "OCO" `shouldBe` Nothing
      pilotInks "CAM" `shouldBe` Just (Inks "#9c9fa2" "#2ecc71")
      pilotInks "BEA" `shouldBe` Just (Inks "#9c9fa2" "#2164d1")

    it "cada tinta en hex de seis cifras en minúsculas, y las dos de cada piloto distintas" $ do
      filter (not . isHex) (concatMap (\(Inks a b) -> [a, b]) inks) `shouldBe` []
      filter (\(Inks a b) -> a == b) inks `shouldBe` []

    it "ninguna pareja se repite, ni al revés" $ do
      length (nub inks) `shouldBe` 22
      [c | (c, i) <- pilotTable, swapped i `elem` inks] `shouldBe` []

    it "los compañeros comparten la tinta del equipo, salvo ANT, en plata + blanco, frente al turquesa de RUS" $ do
      pilotInks "ANT" `shouldBe` Just (Inks "#c0c4c8" "#ffffff")
      fmap inkTeam (pilotInks "RUS") `shouldBe` Just "#00d7b6"
      let teams = [ (a, b) | (a, b) <- zip codes (drop 1 codes), even (length (takeWhile (/= a) codes)) ]
      [ p | p@(a, b) <- teams, fmap inkTeam (pilotInks a) /= fmap inkTeam (pilotInks b) ] `shouldBe` [("ANT", "RUS")]

  describe "Common.ComparisonCard" $ do
    let near a b = abs (a - b) < 1e-9
    it "los modos, en el orden y con el texto del desplegable; abre en Eje y valores" $ do
      map modeLabel modesInOrder `shouldBe` ["Valores", "Solo eje", "Eje y valores"]
      defaultMode `shouldBe` ModeAxisValues

    it "sin sitio para las dos líneas, «Eje y valores» se apaga y se ve como «Solo eje»" $ do
      map (modeEnabled False) modesInOrder `shouldBe` [True, True, False]
      modeOption False ModeAxisValues `shouldBe` "Eje y valores (no cabe)"
      map (shownMode False) modesInOrder `shouldBe` [ModeValues, ModeAxis, ModeAxis]

    it "con sitio, cada modo se ve como se eligió" $ do
      map (modeOption True) modesInOrder `shouldBe` map modeLabel modesInOrder
      map (shownMode True) modesInOrder `shouldBe` modesInOrder

    it "cada modo tiene su valor en el desplegable, y un valor ajeno no es ninguno" $ do
      map (modeFromKey . modeKey) modesInOrder `shouldBe` map Just modesInOrder
      modeFromKey "eje" `shouldBe` Nothing

    it "la fila dice qué hace pulsarla; desde la banda, en «Valores», se vuelve a los valores" $ do
      map (`rowTitle` False) modesInOrder `shouldBe` replicate 3 "Pulsa para ver los sectores como banda"
      map (`rowTitle` True) modesInOrder
        `shouldBe` [ "Pulsa para volver a los valores"
                   , "Pulsa para volver a Inicio · S1 · S2 · S3"
                   , "Pulsa para volver a Inicio · S1 · S2 · S3" ]

    it "Valores pinta los valores; Solo eje, los nombres; Eje y valores, las dos líneas" $ do
      map showsValues modesInOrder `shouldBe` [True, False, True]
      map showsNames modesInOrder `shouldBe` [False, True, True]

    it "la fila mide 33 px con dos líneas y 21 con una" $
      map rowHeight modesInOrder `shouldBe` [21, 21, 33]

    it "en una tarjeta de 326,5 de alto, las dos líneas caben hasta 302,5 de contenido" $ do
      valuesFitMeasured 326.5 302.5 33 `shouldBe` True
      valuesFitMeasured 326.5 291 21 `shouldBe` False

    it "las dos líneas del tipo 2 en Race Overview a 1912 × 914, con las trazas sin crecer" $ do
      -- 50 u: «Eje y valores» cabe con la velocidad en 150
      valuesFitMeasured 338 291 33 `shouldBe` True
      -- con el lienzo crecido 23 px, se descuenta y sigue cabiendo
      valuesFitMeasured 338 314 (33 + 23) `shouldBe` True
      -- 46 u: con la velocidad en 150 no cabe
      valuesFitMeasured 310 291 33 `shouldBe` False

    prop "da lo mismo medir con una línea, con dos o sin fila" measuredFitAgrees

    it "las dos líneas caben si el contenido sin la fila más 33 px no pasa del alto" $ do
      valuesRowFits 292.5 259.5 `shouldBe` True
      valuesRowFits 292.5 260 `shouldBe` False

    it "la tabla de mando abre a la izquierda, y el eje va siempre en el lado contrario" $ do
      defaultControlSide `shouldBe` SideLeft
      map otherSide [SideLeft, SideRight] `shouldBe` [SideRight, SideLeft]

    it "la tarjeta de hoy (893 px): la tabla mide su máximo, 225; eje fuera" $ do
      let l = cardLayout 893
      clStacked l `shouldBe` False
      clControl l `shouldBe` 225
      clChart l `shouldSatisfy` near (893 - 225 - columnGap)
      clAxisInside l `shouldBe` False

    it "el «VS» va al lado de la referencia si cabe en su margen: desde ~185 px de tabla" $ do
      vsBeside carSelectWidth `shouldBe` False
      vsBeside 184 `shouldBe` False
      vsBeside 185 `shouldBe` True
      vsBeside controlMaxWidth `shouldBe` True

    prop "si el «VS» cabe al lado en un ancho, cabe en cualquiera mayor" vsBesideMonotone

    it "la tabla de mando es un tercio, entre el desplegable de piloto y su máximo" $ do
      controlWidth 500 `shouldSatisfy` near (500 / 3)
      controlWidth 400 `shouldBe` carSelectWidth

    it "los cuatro valores, centrados en sus puntos, caben desde ~162,5 px de gráfica" $ do
      valuesFit 162.4 `shouldBe` False
      valuesFit 162.5 `shouldBe` True

    it "las trazas dejan medio valor a la derecha, y a la izquierda el valor se mete la mitad" $ do
      let (left, right) = tracesInset
      right `shouldSatisfy` (>= valueWidth / 2)
      near (valueWidth / 2 - left) left `shouldBe` True

    it "por debajo de ~323,5 px se apila, y apilada la gráfica tiene todo el ancho" $ do
      clStacked (cardLayout 323.5) `shouldBe` False
      cardLayout 323 `shouldBe` CardLayout True 323 323 False

    it "el eje entra por debajo de ~367 px con dos columnas y de ~206 apilada" $
      map (clAxisInside . cardLayout) [367.5, 367, 323, 206.5, 206]
        `shouldBe` [False, True, False, False, True]

    describe "insideAxisLabels" $ do
      let norLec = [0, -0.134, 0.193, 0.617]
          placed side w = [(label, round x :: Int) | (x, _, label) <- insideAxisLabels side w norLec]
      it "NOR contra LEC a la derecha en 160 px: el +0.600 y el +0.400 se apartan de la curva" $
        placed SideRight 160
          `shouldBe` [ ("+0.600 s", 94), ("+0.400 s", 76), ("+0.200 s", 120)
                     , ("\x2212\&0.200 s", 120) ]

      it "a la izquierda nada se aparta: la curva empieza en el cero, que no se escribe" $
        placed SideLeft 160
          `shouldBe` [ ("+0.600 s", 0), ("+0.400 s", 0), ("+0.200 s", 0)
                     , ("\x2212\&0.200 s", 0) ]

      it "sin un tramo libre en su línea, el número no sale" $
        insideAxisLabels SideRight 90 [0, 0.4, -0.4, 0.4, -0.4, 0.4] `shouldBe` []

      it "no pasa de los tres cuartos: con el único hueco en el cuarto de la tabla, no sale" $
        [label | (_, _, label) <- insideAxisLabels SideRight 184.5 [0, 0.3, 0.3, 0.3]]
          `shouldBe` ["+0.250 s", "+0.200 s", "+0.150 s", "+0.100 s", "+0.050 s"]

      prop "cada número cabe en sus tres cuartos de la gráfica y la curva no lo tapa"
        insideLabelsClear

    prop "con dos columnas, tabla, hueco y gráfica suman la tarjeta" twoColumnsAddUp
    prop "la tabla de mando nunca baja del desplegable ni pasa de su máximo" controlWithinBounds
    prop "si los valores caben en un ancho, caben en cualquiera mayor" valuesFitMonotone

  describe "formatDelta" $ do
    it "el positivo lleva +, y el negativo el menos tipográfico" $ do
      formatDelta 0.617 `shouldBe` "+0.617 s"
      formatDelta (-0.134) `shouldBe` "\x2212\&0.134 s"

    it "lo que redondea a cero va sin signo" $ do
      formatDelta 0 `shouldBe` "0.000 s"
      formatDelta (-0.0004) `shouldBe` "0.000 s"

    it "lo no finito es la raya de no-dato" $
      formatDelta (0 / 0) `shouldBe` noData

  -- El formateo de cifras vive en `common` por la misma razón que el escalado del
  -- gráfico: es lógica de presentación de dos widgets y el paquete `frontend` no
  -- tiene suite (2026-08-04 y 2026-08-26). Los casos son los
  -- que motivaron el módulo, medidos contra los endpoints el 2026-08-26, más los
  -- límites del recorte.
  describe "Common.Format" $ do
    it "quita el `.0` que sobra en los puntos de la clasificación" $ do
      formatTrimmed 1 393.0 `shouldBe` "393"
      formatTrimmed 1 712.0 `shouldBe` "712"

    it "conserva el medio punto, que es el motivo de que los puntos sean Double" $
      formatTrimmed 1 393.5 `shouldBe` "393.5"

    it "no emite notación científica, que es lo que `show` hacía con `throttle`" $ do
      -- `show (1.0e-2 :: Double)` == "1.0e-2": una celda mostraría la cadena literal.
      formatFixed 2 1.0e-2 `shouldBe` "0.01"
      formatFixed 2 3.0e-2 `shouldBe` "0.03"

    it "acorta la distancia de 17 dígitos que ensanchaba la tabla de telemetría" $
      -- El `overflow-x` de la tabla de telemetría, en su causa medida.
      formatFixed 1 5.936944444444445 `shouldBe` "5.9"

    it "redondea half-to-even, que es lo que `showFFloat` de base hace" $ do
      -- Medido, no supuesto: 1.5 sube pero 2.5 NO. Un test escrito de memoria
      -- contra el redondeo "de colegio" fallaría aquí, y es la razón de fijarlo.
      formatFixed 0 1.5 `shouldBe` "2"
      formatFixed 0 2.5 `shouldBe` "2"
      formatFixed 0 0.5 `shouldBe` "0"
      formatFixed 0 (-1.5) `shouldBe` "-2"

    it "con 0 decimales no deja el punto colgando" $ do
      formatFixed 0 393.0 `shouldBe` "393"
      formatTrimmed 0 393.0 `shouldBe` "393"

    it "protege los ceros de la parte entera del recorte" $ do
      -- El fallo obvio de implementar el recorte con un solo `dropWhileEnd '0'`.
      formatTrimmed 2 100.0 `shouldBe` "100"
      formatTrimmed 2 1000.0 `shouldBe` "1000"
      formatTrimmed 2 10.5 `shouldBe` "10.5"

    it "el cero es `0` y el cero negativo también" $ do
      formatFixed 2 0.0 `shouldBe` "0.00"
      formatTrimmed 2 0.0 `shouldBe` "0"
      formatTrimmed 2 (-0.0) `shouldBe` "0"

    it "los decimales negativos se tratan como cero, no como error" $
      formatFixed (-3) 393.4 `shouldBe` "393"

    it "el no-dato da la raya y no una palabra inglesa en una celda de cifras" $ do
      -- Quinto no-dato por esta clase de puerta; el NaN de 2026-07-31 venía de FastF1.
      formatFixed 1 (0 / 0) `shouldBe` noData
      formatFixed 1 (1 / 0) `shouldBe` noData
      formatTrimmed 1 (-1 / 0) `shouldBe` noData

    it "`brake` es un booleano metido en un Double y se lee como 0 o 1" $ do
      -- Medido: los 71 puntos reales traen solo esos dos valores.
      formatFixed 0 0.0 `shouldBe` "0"
      formatFixed 0 1.0 `shouldBe` "1"

    -- El reloj de la sesión. La entrada son los segundos que `SessionClock`
    -- lleva, y las tres formas se distinguen solo en cuánto sitio ocupan.
    it "por debajo de la hora, la forma corta se ahorra las horas" $ do
      formatClock ClockCompact 900 `shouldBe` "15:00"
      formatClock ClockCompact 59  `shouldBe` "0:59"
      formatClock ClockCompact 9   `shouldBe` "0:09"
      formatClock ClockCompact 60  `shouldBe` "1:00"

    it "la hora justa es donde la corta cambia de forma" $ do
      formatClock ClockCompact 3599 `shouldBe` "59:59"
      formatClock ClockCompact 3600 `shouldBe` "1:00:00"

    it "la media lleva horas aunque sean cero" $ do
      formatClock ClockHours 900 `shouldBe` "0:15:00"
      formatClock ClockHours 9   `shouldBe` "0:00:09"

    it "la larga rellena la hora a dos dígitos" $ do
      formatClock ClockPadded 900  `shouldBe` "00:15:00"
      formatClock ClockPadded 9    `shouldBe` "00:00:09"
      formatClock ClockPadded 5025 `shouldBe` "01:23:45"

    it "las horas no se envuelven al pasar del día" $ do
      -- 25 h 1 min 1 s. El relleno de la larga es un mínimo, no un recorte.
      formatClock ClockCompact 90061 `shouldBe` "25:01:01"
      formatClock ClockPadded  90061 `shouldBe` "25:01:01"

    it "un restante negativo es cero y no una resta que se fue" $ do
      formatClock ClockCompact (-1) `shouldBe` "0:00"
      formatClock ClockHours   (-1) `shouldBe` "0:00:00"
      formatClock ClockPadded  (-1) `shouldBe` "00:00:00"

    prop "formatFixed nunca emite notación científica" neverScientific
    prop "formatTrimmed no deja cola de ceros ni punto suelto" trimLeavesNoTail
    prop "por encima de la hora, la corta y la media no se distinguen" clockFormsMeet

  -- La aritmética del lienzo libre (2026-09-03), cuarto
  -- módulo de `common` que llega aquí por la puerta del 2026-08-04: el paquete
  -- `frontend` no tiene suite. Aprieta más que los tres anteriores, porque su
  -- consumidor —`Pages.Dashboard`— solo compila bajo GHCJS, así que un error suyo
  -- no aparecería hasta el build completo.
  describe "snapTo" $ do
    it "pega a la celda más cercana, y con 24 divisiones el paso es 5 exacto" $ do
      snapTo gridDivisions 0 `shouldBe` 0
      snapTo gridDivisions 2 `shouldBe` 0
      snapTo gridDivisions 3 `shouldBe` 5
      snapTo gridDivisions 63 `shouldBe` 65
      snapTo gridDivisions canvasSpan `shouldBe` canvasSpan

    it "recorta al lienzo la coordenada que se sale por cualquiera de los dos lados" $ do
      snapTo gridDivisions (-40) `shouldBe` 0
      snapTo gridDivisions 500 `shouldBe` canvasSpan

    -- El imán apagado no es un error ni pide un camino aparte en el consumidor:
    -- es el estado que el interruptor del 2026-09-03 tiene que poder producir.
    it "con divisiones <= 0 el imán está apagado y solo recorta" $ do
      snapTo 0 63 `shouldBe` 63
      snapTo (-1) 63 `shouldBe` 63
      snapTo 0 500 `shouldBe` canvasSpan

    it "las proporciones que el 2026-09-04 promete caen en celda" $ do
      -- Mitad, tercio, cuarto y sexto. El quinto (24) es exacto como número pero
      -- NO cae en celda, que es el resto vivo del riesgo «24 no divide entre 5».
      map (snapTo gridDivisions) [60, 40, 30, 20] `shouldBe` [60, 40, 30, 20]
      snapTo gridDivisions 24 `shouldBe` 25

    prop "es idempotente: pegar algo ya pegado no lo mueve" snapIsIdempotent
    prop "el resultado nunca sale del lienzo" snapStaysInCanvas

  describe "minWidthFor y minHeightFor" $ do
    -- Los números medidos, tipo por tipo: lo único que caza un 30 escrito
    -- donde iba un 35.
    it "son los medidos, como (ancho, alto)" $
      map (\t -> (minWidthFor t, minHeightFor t)) allTypes
        `shouldBe` [ (30, 20), (25, 50), (25, 20)
                   , (20, 20), (20, 20), (25, 25), (20, 60), (20, 20), (25, 20) ]

    it "caen todos en celda del imán" $
      filter ((/= 0) . (`mod` 5)) (concatMap (\t -> [minWidthFor t, minHeightFor t]) allTypes)
        `shouldBe` []

  describe "clampToMin" $ do
    it "sube al mínimo el widget demasiado estrecho para su contenido" $
      wcW (clampToMin (rect LiveTiming (0, 0, 12, 40))) `shouldBe` minWidthFor LiveTiming

    it "sube al mínimo el widget demasiado bajo para su contenido" $
      wcH (clampToMin (rect LapComparison (0, 0, 60, 10))) `shouldBe` minHeightFor LapComparison

    prop "deja intacto al que ya cumple, sin redondear ni pegar a la rejilla, sea del tipo que sea" $
      forAll anyType $ \t x y (NonNegative dw) (NonNegative dh) ->
        let r = rect t (x, y, minWidthFor t + dw, minHeightFor t + dh)
         in clampToMin r === r

    -- El caso que fija el reparto del 2026-09-04 (c). Si esta función moviera el
    -- widget, `fitsAt` no tendría nunca nada que decir sobre un layout saneado y
    -- la marca visible no aparecería jamás.
    it "no mueve nada nunca, ni cuando el widget se sale del lienzo" $ do
      let w = clampToMin (rect LiveTiming (100, 110, 45, 10))
      wcX w `shouldBe` 100
      wcY w `shouldBe` 110
      wcH w `shouldBe` minHeightFor LiveTiming

    it "tampoco recorta al que se sale: agrandar es todo lo que hace" $ do
      let w = clampToMin (rect Custom (0, 0, 200, 150))
      wcW w `shouldBe` 200
      wcH w `shouldBe` 150

    prop "sube siempre al mínimo del tipo, sea cual sea la entrada" (forAll anyType clampReachesMin)

  describe "fitsAt" $ do
    it "acepta al widget que cabe donde dice estar" $
      fitsAt (rect LiveTiming (0, 0, 60, 90)) `shouldBe` True

    it "rechaza al que se sale por la derecha, que es lo que enciende la marca" $
      fitsAt (rect LiveTiming (100, 0, 55, 40)) `shouldBe` False

    it "rechaza al que baja de su ancho mínimo" $
      fitsAt (rect LiveTiming (0, 0, 20, 40)) `shouldBe` False

    it "rechaza la coordenada negativa" $
      fitsAt (rect LiveTiming (-5, 0, 60, 40)) `shouldBe` False

    it "rechaza al que se sale por abajo" $
      fitsAt (rect LiveTiming (0, 100, 60, 90)) `shouldBe` False

    it "rechaza al que baja de su alto mínimo" $
      fitsAt (rect LapComparison (60, 35, 60, 45)) `shouldBe` False

    it "rechaza la coordenada vertical negativa" $
      fitsAt (rect LiveTiming (0, -5, 60, 40)) `shouldBe` False

    it "acepta al que llega justo al borde de abajo" $
      fitsAt (rect ConstructorStats (60, 90, 60, 30)) `shouldBe` True

  -- Cada caso vale para cualquier par de tipos: el solape es de rectángulos.
  describe "overlaps" $ do
    let anyPair f = forAll anyType $ \a -> forAll anyType (f a)

    prop "dos widgets separados no se enciman" $ anyPair $ \a b ->
      not (overlaps (rect a (0, 0, 50, 50)) (rect b (60, 60, 50, 50)))

    -- El caso que el grupo acoplado del 2026-09-03 (b) produce constantemente:
    -- dentro de un grupo el borde entre dos miembros ES un separador compartido.
    prop "el borde compartido no es solape" $ anyPair $ \a b ->
      not (overlaps (rect a (0, 0, 60, 90)) (rect b (60, 0, 60, 35)))
        && not (overlaps (rect a (60, 0, 60, 35)) (rect b (60, 35, 60, 35)))

    prop "un solo píxel de invasión ya es solape" $ anyPair $ \a b ->
      overlaps (rect a (0, 0, 61, 90)) (rect b (60, 0, 60, 35))

    prop "un widget contenido en otro sí solapa, y no es un caso límite que esconder" $ anyPair $ \a b ->
      overlaps (rect a (0, 0, 120, 120)) (rect b (10, 10, 20, 20))

    prop "un widget solapa consigo mismo" $ forAll anyType $ \a ->
      overlaps (rect a (0, 0, 60, 90)) (rect a (0, 0, 60, 90))

    prop "es simétrica" (anyPair overlapIsSymmetric)

  -- La traducción del rectángulo a CSS (2026-09-07). Lo que
  -- se prueba NO es la aritmética —con `calc` la hace el navegador y aquí no hay
  -- ninguna división— sino que la traducción __no pierde nada__: si la unidad
  -- viaja literal, la exactitud de los bordes compartidos es consecuencia y no
  -- hace falta una cota de redondeo que probar.
  describe "slotStyle" $ do
    it "emite la unidad y el lienzo tal cual, sin dividir" $
      spanCss 35 `shouldBe` "calc(35 * 100% / 120)"

    -- El caso que motivó `calc`: 35·100/120 = 29.1666… Si alguna unidad llegara
    -- a producir un decimal, la división se estaría haciendo aquí.
    it "ninguna unidad del lienzo produce un decimal" $
      filter (T.any (== '.')) (map spanCss [0 .. canvasSpan]) `shouldBe` []

    it "emite las cuatro declaraciones, y ninguna más" $
      map (T.takeWhile (/= ':')) (T.splitOn "; " (slotStyle (rect LiveTiming (0, 0, 60, 90))))
        `shouldBe` ["left", "top", "width", "height"]

    -- El borde entre `live-timing` y `driver-stats` en Race Overview: el bajo de
    -- uno y el alto del otro tienen que salir como la MISMA cantidad, no como dos
    -- redondeos que casi coinciden. Es lo que impide la raya de fondo o el píxel
    -- montado entre dos widgets pegados.
    it "el borde compartido de dos widgets pegados es la misma cantidad exacta" $
      let arriba = rect LiveTiming      (0,  0, 60, 90)
          abajo  = rect HistoricalStats (0, 90, 60, 30)
       in spanCss (wcY arriba + wcH arriba) `shouldBe` spanCss (wcY abajo)

    it "el widget que llena el lienzo va del 0 al 100 %" $
      map slotStyle qualyCards
        `shouldBe` [ "left: calc(0 * 100% / 120); top: calc(0 * 100% / 120); \
                     \width: calc(120 * 100% / 120); height: calc(120 * 100% / 120)" ]

    -- Las 5 unidades bajo `lap-comparison` son un hueco deliberado (los huecos
    -- son legales desde el 2026-09-03) y existen para comprobar que el lienzo NO
    -- los rellena solo. Si la traducción los cerrara por redondeo, la
    -- comprobación visual de hoy diría que sí los rellena y sería mentira.
    it "el hueco bajo lap-comparison sobrevive a la traducción" $
      spanCss 85 `shouldNotBe` spanCss 90

  -- __El caso que más vale de todo el bloque.__ Los rectángulos de
  -- `Common.FixedLayouts` están escritos a mano y un typo NO lo caza el compilador —
  -- mismo riesgo que los `WidgetId` literales del 2026-09-01, con la misma
  -- consecuencia: se nota al mirar la página, no al compilar.
  describe "applyDrag" $ do
    let onRace wid d = applyDrag gridDivisions raceOverviewCards (d (WidgetId wid))
        rects        = fmap (map (\w -> (wcX w, wcY w, wcW w, wcH w)))
        column       = [ rectNamed "c1" Custom (0,  0, 30, 40)
                       , rectNamed "c2" Custom (0, 40, 30, 40)
                       , rectNamed "c3" Custom (0, 80, 30, 40) ]
        onColumn divs wid d = rects (applyDrag divs column (d (WidgetId wid)))

    it "Constructores encima de Lap Comparison: la tapa de lado a lado y Lap Comparison baja entera" $
      rects (onRace "constructor-stats" (\w -> MoveTo w 60 0))
        `shouldBe` Just [(0, 0, 60, 90), (60, 30, 60, 85), (0, 90, 60, 30), (60, 0, 60, 30)]

    it "Lap Comparison 20 a la izquierda: Live Timing se estrecha por el lado del menor solape" $
      rects (onRace "lap-comparison" (\w -> MoveTo w 40 0))
        `shouldBe` Just [(0, 0, 40, 90), (40, 0, 60, 85), (0, 90, 60, 30), (60, 90, 60, 30)]

    -- Con Pilotos en y = 35, Lap Comparison no cabe encima (35 es menos que su mínimo,
    -- 50) ni debajo (35 + 30 + 50 + los 20 de Constructores suman 135): la columna no
    -- cabe, y en una columna no se prueba el otro eje.
    it "Pilotos a la columna derecha no se deja, con el imán y sin él" $ do
      onRace "driver-stats" (\w -> MoveTo w 60 35) `shouldBe` Nothing
      applyDrag 0 raceOverviewCards (MoveTo (WidgetId "driver-stats") 60 35) `shouldBe` Nothing

    it "estirar Lap Comparison empuja la columna, y Constructores encoge hasta su mínimo" $
      rects (onRace "lap-comparison" (\w -> ResizeTo w 60 100))
        `shouldBe` Just [(0, 0, 60, 90), (60, 0, 60, 100), (0, 90, 60, 30), (60, 100, 60, 20)]

    it "Live Timing sobre la columna derecha intercambia las columnas" $
      rects (onRace "live-timing" (\w -> MoveTo w 60 0))
        `shouldBe` Just [(60, 0, 60, 90), (0, 0, 60, 85), (0, 90, 60, 30), (60, 90, 60, 30)]

    it "soltar en el mismo sitio no cambia nada" $
      onRace "lap-comparison" (\w -> MoveTo w 60 0) `shouldBe` Just raceOverviewCards

    it "lo que se sale del lienzo se queda en el borde" $
      onRace "constructor-stats" (\w -> MoveTo w 200 200) `shouldBe` Just raceOverviewCards

    it "un widget que no está no se deja" $
      onRace "no-existe" (\w -> MoveTo w 0 0) `shouldBe` Nothing

    it "en una columna, la de abajo arriba del todo reordena y la de arriba abajo también" $ do
      onColumn gridDivisions "c3" (\w -> MoveTo w 0 0)
        `shouldBe` Just [(0, 40, 30, 40), (0, 80, 30, 40), (0, 0, 30, 40)]
      onColumn gridDivisions "c1" (\w -> MoveTo w 0 80)
        `shouldBe` Just [(0, 80, 30, 40), (0, 0, 30, 40), (0, 40, 30, 40)]

    it "en una fila, la de la derecha a la izquierda del todo reordena" $
      rects (applyDrag gridDivisions
               [ rectNamed "f1" Custom (0, 0, 30, 40), rectNamed "f2" Custom (30, 0, 30, 40)
               , rectNamed "f3" Custom (60, 0, 30, 40) ]
               (MoveTo (WidgetId "f3") 0 0))
        `shouldBe` Just [(30, 0, 30, 40), (60, 0, 30, 40), (0, 0, 30, 40)]

    it "estirar hasta tapar entera a la de abajo la empuja hacia donde crece" $
      onColumn gridDivisions "c1" (\w -> ResizeTo w 30 80)
        `shouldBe` Just [(0, 0, 30, 80), (0, 80, 30, 20), (0, 100, 30, 20)]

    -- La cadena encoge en proporción; con el imán, cada alto al múltiplo de 5 y la
    -- del borde se queda con lo que sobre; sin él, de 1 en 1.
    it "el redondeo del encogido sigue al imán" $ do
      onColumn gridDivisions "c1" (\w -> ResizeTo w 30 57)
        `shouldBe` Just [(0, 0, 30, 57), (0, 57, 30, 30), (0, 87, 30, 33)]
      onColumn 0 "c1" (\w -> ResizeTo w 30 57)
        `shouldBe` Just [(0, 0, 30, 57), (0, 57, 30, 31), (0, 88, 30, 32)]

    prop "a lo que se llega arrastrando, los mismos widgets, sin solapes y cabiendo" $
      forAll reachableLayout (\(factory, l) -> validAfter factory l)
    prop "tras un sí, los mismos widgets, sin solapes y cabiendo" $
      forAll reachableLayout (dragKeepsLayoutValid . snd)
    prop "la que se lleva queda donde se pide, dentro del lienzo y con su tamaño" $
      forAll reachableLayout (moveKeepsHeld . snd)
    prop "cada apartada se mueve en un solo eje: conserva x y ancho, o y y alto" $
      forAll reachableLayout (pushedKeepOneAxis . snd)
    prop "con el imán siempre y el gesto pegado, ninguna apartada crece en todo el recorrido" $
      forAll (elements [raceOverviewCards, strategyCards]) $ \factory ->
        forAll (choose (0, 6)) $ \n ->
          forAll (vectorOf n arbitrary) (snappedWalkNoneGrows factory)
    -- El control de la de arriba: con el gesto sin pegar, que la página no manda,
    -- el mismo detector sí ve crecer una apartada; pegado, el mismo gesto no.
    it "sin pegar, Lap Comparison crece de 50 a 52; pegado, nadie crece" $ do
      let cs    = WidgetId "constructor-stats"
          start =
            [ rectNamed "live-timing"       LiveTiming       ( 0,  0, 120, 49)
            , rectNamed "lap-comparison"    LapComparison    (60, 49,  60, 50)
            , rectNamed "driver-stats"      HistoricalStats  ( 0, 90,  60, 30)
            , rectNamed "constructor-stats" ConstructorStats (60, 99,  60, 21)
            ]
          moveTo x y = applyDrag gridDivisions start (MoveTo cs x y)
      fmap (grownBesides cs start) (moveTo 52 7) `shouldBe` Just True
      fmap (map wcH) (moveTo 52 7) `shouldBe` Just [40, 52, 30, 21]
      fmap (grownBesides cs start) (moveTo (snapTo gridDivisions 52) (snapTo gridDivisions 7))
        `shouldBe` Just False

  -- Un lienzo de 1200 × 600 px: 10 px por unidad en x y 5 en y, para que las
  -- cuentas salgan exactas en coma flotante.
  describe "Common.Carry" $ do
    let cs       = WidgetId "constructor-stats"
        canvas   = (1200, 600)
        grabbed  = stepBoard True (Press cs ByTitle (700, 500) canvas) (boardOf raceOverviewCards)
        toY y alt = stepBoard True (Point (700, 500 + (y - 90) * 5) alt) grabbed
        rects    = map (\w -> (wcX w, wcY w, wcW w, wcH w))

    it "el imán: la rejilla si está encendido sin Alt o apagado con Alt; si no, de 1 en 1" $
      map (uncurry magnetDivisions) [(True, False), (True, True), (False, True), (False, False)]
        `shouldBe` [gridDivisions, 0, gridDivisions, 0]

    it "Constructores en y = 2,25: se pinta ahí, el contorno cae en 0 y Lap Comparison baja a 30" $ do
      let s = scene True (toY 2.25 False)
      sceneHeld s `shouldBe` Just (Held cs 60 2.25 60 30 True)
      fmap (\t -> (wcX t, wcY t, wcW t, wcH t)) (sceneTarget s) `shouldBe` Just (60, 0, 60, 30)
      rects (sceneCards s)
        `shouldBe` [(0, 0, 60, 90), (60, 30, 60, 85), (0, 90, 60, 30), (60, 0, 60, 30)]

    it "en y = 37,25 no se deja: las demás se quedan en la foto y no hay contorno" $ do
      let s = scene True (toY 37.25 False)
      fmap heldFits (sceneHeld s) `shouldBe` Just False
      sceneCards s `shouldBe` raceOverviewCards
      sceneTarget s `shouldBe` Nothing

    it "soltar deja el empuje; soltar donde no se deja, Esc y un clic sin mover dejan la foto" $ do
      rects (boardLayout (stepBoard True Release (toY 2.25 False)))
        `shouldBe` [(0, 0, 60, 90), (60, 30, 60, 85), (0, 90, 60, 30), (60, 0, 60, 30)]
      boardLayout (stepBoard True Release (toY 37.25 False)) `shouldBe` raceOverviewCards
      boardLayout (stepBoard True Cancel (toY 2.25 False)) `shouldBe` raceOverviewCards
      boardLayout (stepBoard True Release grabbed) `shouldBe` raceOverviewCards
      boardCarry (stepBoard True Cancel (toY 2.25 False)) `shouldBe` Nothing

    it "con Alt, el imán encendido redondea de 1 en 1: el contorno cae en 2" $ do
      fmap wcY (sceneTarget (scene True (toY 2.25 True))) `shouldBe` Just 2
      fmap wcY (sceneTarget (scene True (stepBoard True (AltKey True) (toY 2.25 False)))) `shouldBe` Just 2

    it "fuera del lienzo, la que se lleva se queda en el borde" $ do
      let far = stepBoard True (Point (90000, -90000) False) grabbed
      fmap (\h -> (heldX h, heldY h)) (sceneHeld (scene True far)) `shouldBe` Just (60, 0)

    it "sin nada cogido no pasa nada, y no se coge otra mientras se lleva una ni con el lienzo sin medir" $ do
      let idle = boardOf raceOverviewCards
      map (\h -> stepBoard True h idle) [Point (1, 2) False, AltKey True, Release, Cancel]
        `shouldBe` replicate 4 idle
      stepBoard True (Press cs ByTitle (1, 2) (0, 600)) idle `shouldBe` idle
      stepBoard True (Press (WidgetId "nadie") ByTitle (1, 2) canvas) idle `shouldBe` idle
      fmap carryId (boardCarry (stepBoard True (Press (WidgetId "lap-comparison") ByCorner (1, 2) canvas) grabbed))
        `shouldBe` Just cs

    it "por la esquina, Lap Comparison a 96,25 de alto: el contorno en 95 y Constructores encoge a 25" $ do
      let lc = WidgetId "lap-comparison"
          s  = scene True (stepBoard True (Point (700, 500 + 11.25 * 5) False)
                 (stepBoard True (Press lc ByCorner (700, 500) canvas) (boardOf raceOverviewCards)))
      sceneHeld s `shouldBe` Just (Held lc 60 0 60 96.25 True)
      fmap (\t -> (wcX t, wcY t, wcW t, wcH t)) (sceneTarget s) `shouldBe` Just (60, 0, 60, 95)
      rects (sceneCards s)
        `shouldBe` [(0, 0, 60, 90), (60, 0, 60, 95), (0, 90, 60, 30), (60, 95, 60, 25)]

    it "por la esquina, de 105 en adelante no se deja; y no baja de su mínimo ni se sale del lienzo" $ do
      let lc       = WidgetId "lap-comparison"
          stretch p = scene True (stepBoard True (Point p False)
                        (stepBoard True (Press lc ByCorner (700, 500) canvas) (boardOf raceOverviewCards)))
      fmap heldFits (sceneHeld (stretch (700, 500 + 22.5 * 5))) `shouldBe` Just False
      fmap (\h -> (heldW h, heldH h)) (sceneHeld (stretch (-90000, -90000))) `shouldBe` Just (25, 50)
      fmap (\h -> (heldW h, heldH h)) (sceneHeld (stretch (90000, 90000))) `shouldBe` Just (60, 120)

    it "el estilo de la que se lleva: su rectángulo con dos decimales" $
      heldStyle (Held cs 60 37.25 60 30 True)
        `shouldBe` "left: calc(60.00 * 100% / 120); top: calc(37.25 * 100% / 120); \
                   \width: calc(60.00 * 100% / 120); height: calc(30.00 * 100% / 120)"

    prop "lo que enseña el contorno es lo que queda al soltar, y si no se deja queda la foto" $
      forAll reachableLayout (carryShowsDrop . snd)

    it "por el título y por la esquina no hay compañera" $ do
      sceneMate (scene True (toY 2.25 False)) `shouldBe` Nothing
      sceneMate (scene True (boardOf raceOverviewCards)) `shouldBe` Nothing

    -- Un lienzo de 1200 × 1200 px: 10 px por unidad en los dos ejes.
    describe "por el tirador del bloque" $ do
      let ida      = WidgetId "a"
          idb      = WidgetId "b"
          cardA    = rectNamed "a" LapComparison (0, 0, 60, 50)
          cardB    = rectNamed "b" LiveTiming (60, 0, 60, 40)
          cardC    = rectNamed "c" ConstructorStats (0, 50, 120, 30)
          square   = (1200, 1200)
          pair     = [cardA, cardB]
          trio     = [cardA, cardB, cardC]
          virtual  = cardA { wcW = 120, wcH = 50 }
          grab l   = stepBoard True (Press ida (ByBlock idb) (500, 500) square) (boardOf l)
          by (dx, dy) l = stepBoard True (Point (500 + dx, 500 + dy) False) (grab l)
          dropAt d l    = boardLayout (stepBoard True Release (by d l))
          -- El layout de la virtual tras el empuje, repartido a las dos.
          spread l = case l of
            v : rest -> Just (cardA { wcX = wcX v, wcY = wcY v } : cardB { wcX = wcX v + 60, wcY = wcY v } : rest)
            _        -> Nothing

      it "el rectángulo que envuelve a las dos" $
        blockRect cardA cardB `shouldBe` (0, 0, 120, 50)

      it "+50 px en y: las dos bajan 5 sin cambiar anchos ni altos" $
        rects (dropAt (0, 50) pair) `shouldBe` [(0, 5, 60, 50), (60, 5, 60, 40)]

      it "con el imán, +23 px cae en 0 y +27 en 5" $
        map (\dy -> map wcY (dropAt (0, dy) pair)) [23, 27] `shouldBe` [[0, 0], [5, 5]]

      it "hacia la izquierda más allá del borde: x clavado en 0 y la compañera en 60" $ do
        rects (dropAt (-90000, 0) pair) `shouldBe` [(0, 0, 60, 50), (60, 0, 60, 40)]
        fmap heldX (sceneHeld (scene True (by (-90000, 0) pair))) `shouldBe` Just 0
        fmap heldX (sceneMate (scene True (by (-90000, 0) pair))) `shouldBe` Just 60

      it "Esc deja la foto" $ do
        boardLayout (stepBoard True Cancel (by (0, 50) pair)) `shouldBe` pair
        boardCarry (stepBoard True Cancel (by (0, 50) pair)) `shouldBe` Nothing

      it "con una compañera que no está, coger no hace nada" $
        stepBoard True (Press ida (ByBlock (WidgetId "nadie")) (500, 500) square) (boardOf pair)
          `shouldBe` boardOf pair

      it "la cogida y la compañera se pintan con el mismo desplazamiento" $ do
        let s = scene True (by (0, 50) pair)
        sceneHeld s `shouldBe` Just (Held ida 0 5 60 50 True)
        sceneMate s `shouldBe` Just (Held idb 60 5 60 40 True)
        fmap (\t -> (wcX t, wcY t, wcW t, wcH t)) (sceneTarget s) `shouldBe` Just (0, 5, 60, 50)

      it "con una tercera debajo y +100 px, las dos quedan como la virtual de 120 × 50 tras el empuje" $ do
        let expected = applyDrag gridDivisions [virtual, cardC] (MoveTo ida 0 10) >>= spread
        fmap (map wcY) expected `shouldBe` Just [10, 10, 60]
        Just (dropAt (0, 100) trio) `shouldBe` expected
        Just (sceneCards (scene True (by (0, 100) trio))) `shouldBe` expected

      prop "las dos se mueven como la virtual repartida; si no se deja, queda la foto" $
        forAll ((,) <$> choose (-400, 1400) <*> choose (-400, 400)) $ \(dy, dx) ->
          let moved   = by (fromIntegral (dx :: Int), fromIntegral (dy :: Int)) trio
              s       = scene True moved
              dropped = boardLayout (stepBoard True Release moved)
          in case (sceneHeld s, dropped) of
               (Just h, a' : b' : _) | heldFits h ->
                 dropped == sceneCards s
                   && wcY a' == wcY b' && wcX b' == wcX a' + 60
                   && Just dropped == (applyDrag gridDivisions [virtual, cardC] (MoveTo ida (wcX a') (wcY a')) >>= spread)
               _ -> dropped == trio && sceneCards s == trio

  describe "Common.Saved" $ do
    let place w (x, y, wd, ht) = w { wcX = x, wcY = y, wcW = wd, wcH = ht }
        -- Constructores sube arriba del todo y Lap Comparison baja a 30.
        moved = zipWith place raceOverviewCards
                  [(0, 0, 60, 90), (60, 30, 60, 85), (0, 90, 60, 30), (60, 0, 60, 30)]
        moving wid r = map (\w -> if widgetId w == WidgetId wid then place w r else w) raceOverviewCards
        raceSides  = factoryControls raceOverviewCards
        lapCard f  = Map.adjust f (WidgetId "lap-comparison")
        rightSides = lapCard (\c -> c { ccSide = SideRight }) raceSides
        -- Sin grupos, como todo lo guardado antes de que existieran.
        seen (c, ws)  = Shown { shownControls = c, shownGroups = [], shownCards = ws, shownTableColumns = Map.empty, shownPairs = [] }
        saveWith c ws = saveLayout (seen (c, ws))
        back ws c     = FromSaved (seen (c, ws))
        factoryAt c ws = atFactory Fixed.raceOverview (seen (c, ws))
        save       = saveWith raceSides
        -- El formato de antes de los tipos: un rectángulo por tarjeta, sin `savedType`.
        untyped ws = "[" <> T.intercalate ","
          [ "{\"savedId\":\"" <> i <> "\",\"savedX\":" <> n (wcX w) <> ",\"savedY\":" <> n (wcY w)
              <> ",\"savedW\":" <> n (wcW w) <> ",\"savedH\":" <> n (wcH w) <> "}"
          | w <- ws, let WidgetId i = widgetId w ] <> "]"
        n = T.pack . show
        -- «Leclerc» en Live Timing y Lap Comparison, y «Contra P1», vacío.
        leclerc   = CardGroup (GroupId "g1") "Leclerc" ["LEC"] Nothing
        contraP1  = CardGroup (GroupId "g2") "Contra P1" [] (Just "FP1")
        joining wid gs = map (\w -> if widgetId w == WidgetId wid then w { widgetGroups = map GroupId gs } else w)
        grouped   = joining "live-timing" ["g1"] (joining "lap-comparison" ["g1", "g2"] moved)
        withGroups = Shown { shownControls = rightSides, shownGroups = [leclerc, contraP1], shownCards = grouped
                           , shownTableColumns = Map.empty, shownPairs = [] }

    it "sin nada guardado, el de fábrica y sin aviso" $
      restoreLayout raceOverviewCards Nothing `shouldBe` FromFactory

    it "el de fábrica lo es en cualquier orden; una tarjeta movida o un lado cambiado, no" $
      map (\(sides, shown) -> factoryAt sides shown)
          [ (raceSides, raceOverviewCards)
          , (raceSides, reverse raceOverviewCards)
          , (raceSides, moved)
          , (raceSides, moving "lap-comparison" (60, 0, 60, 86))
          , (rightSides, raceOverviewCards)
          ]
        `shouldBe` [True, True, False, False, False]

    it "lo movido y vuelto a su sitio es otra vez el de fábrica" $
      factoryAt raceSides (moving "lap-comparison" (60, 0, 60, 85))
        `shouldBe` True

    it "dos estados se ven igual con los mismos rectángulos y lados, y no si cambia uno" $
      map (sameShown (seen (rightSides, moved)) . seen)
          [(rightSides, reverse moved), (raceSides, moved), (rightSides, raceOverviewCards)]
        `shouldBe` [True, False, False]

    it "con un grupo de más, una tarjeta en otro grupo o un grupo cambiado, ya no se ven igual" $
      map (sameShown withGroups)
          [ withGroups { shownCards = reverse grouped }
          , withGroups { shownGroups = [leclerc] }
          , withGroups { shownCards = joining "live-timing" [] grouped }
          , withGroups { shownGroups = [leclerc { groupDrivers = ["LEC", "NOR"] }, contraP1] }
          ]
        `shouldBe` [True, False, False, False]

    it "un layout con grupos no es el de fábrica, aunque las tarjetas estén en su sitio" $
      map (atFactory Fixed.raceOverview)
          [ Shown { shownControls = raceSides, shownGroups = [contraP1], shownCards = raceOverviewCards, shownTableColumns = Map.empty, shownPairs = [] }
          , Shown { shownControls = raceSides, shownGroups = [], shownCards = joining "live-timing" ["g1"] raceOverviewCards
                  , shownTableColumns = Map.empty, shownPairs = [] }
          , Shown { shownControls = raceSides, shownGroups = [], shownCards = raceOverviewCards, shownTableColumns = Map.empty, shownPairs = [] }
          ]
        `shouldBe` [False, False, True]

    it "los grupos y los de cada tarjeta se guardan y vuelven tal cual" $
      restoreLayout raceOverviewCards (Just (saveLayout withGroups)) `shouldBe` FromSaved withGroups

    let stateFirst = Map.singleton (WidgetId "live-timing")
                       (["state", "team", "gap", "interval", "last", "best", "s1", "s2", "s3"], ["team"])
        withColumns = (seen (raceSides, moved)) { shownTableColumns = stateFirst }
        fromSavedOf (FromSaved s) = Just s
        fromSavedOf _             = Nothing

    it "las columnas de un Live Timing se guardan y vuelven tal cual" $ do
      saveLayout withColumns `shouldSatisfy` T.isInfixOf "savedColumns"
      restoreLayout raceOverviewCards (Just (saveLayout withColumns)) `shouldBe` FromSaved withColumns

    it "las columnas de Pilotos y Constructores se guardan y vuelven, leídas contra las suyas" $ do
      let tables = Map.fromList
            [ (WidgetId "driver-stats", (["wins", "points", "name"], ["name"]))
            , (WidgetId "constructor-stats", (["wins", "points"], [])) ]
          withTables = (seen (raceSides, moved)) { shownTableColumns = tables }
          liveNames = Map.fromList [(WidgetId "driver-stats", (["gap", "team"], ["gap"]))]
      restoreLayout raceOverviewCards (Just (saveLayout withTables)) `shouldBe` FromSaved withTables
      fmap shownTableColumns (fromSavedOf (restoreLayout raceOverviewCards
          (Just (saveLayout ((seen (raceSides, moved)) { shownTableColumns = liveNames })))))
        `shouldBe` Just Map.empty

    it "lo guardado sin columnas vuelve con las de fábrica" $ do
      save moved `shouldSatisfy` (not . T.isInfixOf "savedColumns")
      fmap shownTableColumns (fromSavedOf (restoreLayout raceOverviewCards (Just (save moved))))
        `shouldBe` Just Map.empty

    it "las columnas guardadas se leen sin los nombres que no se conocen, y las de fábrica no cuentan" $ do
      let with cols = T.replace "\"savedType\":\"LiveTiming\""
                        ("\"savedType\":\"LiveTiming\",\"savedColumns\":" <> cols) (save moved)
          columnsOf = fmap shownTableColumns . fromSavedOf . restoreLayout raceOverviewCards . Just . with
      columnsOf "[[\"state\",\"foo\",\"team\",\"gap\",\"interval\",\"last\",\"best\"],[\"team\",\"foo\"]]"
        `shouldBe` Just stateFirst
      columnsOf "[[\"team\",\"gap\",\"interval\",\"last\",\"best\",\"state\"],[]]" `shouldBe` Just Map.empty

    it "con una columna movida no es el de fábrica, ni lo mismo que al entrar" $ do
      let atStart = seen (raceSides, raceOverviewCards)
          movedCol = atStart { shownTableColumns = Map.singleton (WidgetId "live-timing")
                                 (["state", "team", "gap", "interval", "last", "best"], []) }
      map (atFactory Fixed.raceOverview) [atStart, movedCol] `shouldBe` [True, False]
      sameShown atStart movedCol `shouldBe` False

    it "lo guardado antes de los grupos (una lista de tarjetas) se lee, sin grupos" $ do
      let old = "[{\"savedId\":\"lap-comparison\",\"savedX\":60,\"savedY\":0,\"savedW\":60,\"savedH\":85},\
                \{\"savedId\":\"live-timing\",\"savedX\":0,\"savedY\":0,\"savedW\":60,\"savedH\":90},\
                \{\"savedId\":\"driver-stats\",\"savedX\":0,\"savedY\":90,\"savedW\":60,\"savedH\":30},\
                \{\"savedId\":\"constructor-stats\",\"savedX\":60,\"savedY\":90,\"savedW\":60,\"savedH\":30}]"
      map widgetId raceOverviewCards
        `shouldBe` map WidgetId ["live-timing", "lap-comparison", "driver-stats", "constructor-stats"]
      restoreLayout raceOverviewCards (Just old) `shouldBe` back raceOverviewCards raceSides

    it "sin grupos se sigue escribiendo la lista de tarjetas; con alguno, tarjetas y grupos" $ do
      saveLayout (seen (raceSides, moved)) `shouldBe` save moved
      save moved `shouldSatisfy` T.isPrefixOf "["
      save moved `shouldSatisfy` (not . T.isInfixOf "savedGroups")
      decodeStrictText (saveLayout (Shown { shownControls = factoryControls qualyCards, shownGroups = [contraP1], shownCards = qualyCards
                                           , shownTableColumns = Map.empty, shownPairs = [] }))
        `shouldBe` (decodeStrictText
          "{\"savedCards\":[{\"savedId\":\"qualy-live-timing\",\"savedX\":0,\"savedY\":0,\"savedW\":120,\"savedH\":120,\"savedType\":\"LiveTiming\"}],\
          \\"savedLayoutGroups\":[{\"groupId\":\"g2\",\"groupName\":\"Contra P1\",\"groupDrivers\":[],\"groupSession\":\"FP1\"}]}"
          :: Maybe Value)
      decodeStrictText (saveLayout (seen (Map.empty, joining "qualy-live-timing" ["g1"] qualyCards)))
        `shouldBe` (decodeStrictText
          "{\"savedCards\":[{\"savedId\":\"qualy-live-timing\",\"savedX\":0,\"savedY\":0,\"savedW\":120,\"savedH\":120,\"savedType\":\"LiveTiming\",\
          \\"savedGroups\":[\"g1\"]}],\"savedLayoutGroups\":[]}"
          :: Maybe Value)

    it "con grupos, lo que no encaja no conserva nada, tampoco los grupos" $
      map (restoreLayout raceOverviewCards . Just)
        [ saveLayout withGroups { shownCards = moving "lap-comparison" (60, 35, 60, 45) }
        , T.replace "\"savedLayoutGroups\"" "\"grupos\"" (saveLayout withGroups)
        , T.replace "\"groupName\":\"Leclerc\"" "\"groupName\":7" (saveLayout withGroups)
        ]
        `shouldBe` replicate 3 Unfit

    it "con tipos guardados, la lista guardada es el layout entero: una de fábrica que falte está sacada" $ do
      let without = filter ((/= WidgetId "constructor-stats") . widgetId) raceOverviewCards
      restoreLayout raceOverviewCards (Just (saveWith raceSides without))
        `shouldBe` back without raceSides
      factoryAt raceSides without `shouldBe` False

    it "con tipos guardados, una tarjeta añadida se monta con su tipo y su rectángulo" $ do
      let tyres = rectNamed "tyre-strategy-2" TyreStrategy (60, 90, 60, 30)
          added = filter ((/= WidgetId "constructor-stats") . widgetId) raceOverviewCards <> [tyres]
      restoreLayout raceOverviewCards (Just (saveWith raceSides added))
        `shouldBe` back added raceSides

    it "con tipos guardados, una Lap Comparison añadida lleva el control de fábrica" $ do
      let lap2  = rectNamed "lap-comparison-2" LapComparison (60, 0, 60, 120)
          added = filter ((`elem` map WidgetId ["live-timing", "driver-stats"]) . widgetId) raceOverviewCards
                    <> [lap2]
          ctl   = Map.singleton (WidgetId "lap-comparison-2") defaultControl
      restoreLayout raceOverviewCards (Just (saveWith Map.empty added)) `shouldBe` back added ctl

    it "unas tarjetas guardadas con tipo y otras sin él no encajan" $
      restoreLayout raceOverviewCards
          (Just (T.replace ",\"savedType\":\"ConstructorStats\"" "" (save moved)))
        `shouldBe` Unfit

    it "ida y vuelta con una tarjeta sacada y otra añadida" $ do
      let tyres = rectNamed "tyre-strategy-2" TyreStrategy (60, 90, 60, 30)
          shown = seen (raceSides, filter ((/= WidgetId "constructor-stats") . widgetId) raceOverviewCards <> [tyres])
      restoreLayout raceOverviewCards (Just (saveLayout shown)) `shouldBe` FromSaved shown

    -- «Carrera» guardado sin tipos tiene las tres tarjetas de antes de la Radio.
    let withoutRadio = filter ((/= WidgetId "radio") . widgetId) raceCards
        controlAt60 = map (\w -> if widgetId w == WidgetId "race-control" then place w (60, 0, 60, 40) else w)
                        withoutRadio

    it "Carrera sin tipos y sin la Radio: se monta, y la Radio en su sitio de fábrica si no se encima" $
      restoreLayout raceCards (Just (untyped withoutRadio)) `shouldBe` back raceCards Map.empty

    it "Carrera sin tipos y sin la Radio: si su sitio se encima con otra, se monta sin ella" $
      restoreLayout raceCards (Just (untyped controlAt60)) `shouldBe` back controlAt60 Map.empty

    it "Carrera con tipos y sin la Radio: está sacada, aunque su sitio esté libre" $
      restoreLayout raceCards (Just (saveWith Map.empty withoutRadio)) `shouldBe` back withoutRadio Map.empty

    it "la pregunta de «Restablecer» dice cuántos grupos se quitan, si hay alguno" $
      map (`resetQuestion` 0) [0, 1, 2, 5]
        `shouldBe` [ "¿Volver a la configuración predeterminada?"
                   , "¿Volver a la configuración predeterminada? Se quita 1 grupo."
                   , "¿Volver a la configuración predeterminada? Se quitan 2 grupos."
                   , "¿Volver a la configuración predeterminada? Se quitan 5 grupos."
                   ]

    it "la pregunta de «Restablecer» dice, en otra frase, cuántos emparejados se deshacen" $ do
      resetQuestion 1 1
        `shouldBe` "¿Volver a la configuración predeterminada? Se quita 1 grupo. Se deshace 1 emparejado."
      resetQuestion 0 2
        `shouldBe` "¿Volver a la configuración predeterminada? Se deshacen 2 emparejados."

    let besides   = CardPair (WidgetId "live-timing") (WidgetId "lap-comparison")
        apart     = CardPair (WidgetId "driver-stats") (WidgetId "lap-comparison")
        withPairs = (seen (raceSides, raceOverviewCards)) { shownPairs = [besides] }

    it "ida y vuelta con un emparejado, que deja de ser el de fábrica" $ do
      restoreLayout raceOverviewCards (Just (saveLayout withPairs)) `shouldBe` FromSaved withPairs
      atFactory Fixed.raceOverview withPairs `shouldBe` False

    it "lo guardado sin emparejados no tiene ninguno, y no los escribe" $ do
      saveLayout withGroups `shouldSatisfy` (not . T.isInfixOf "savedPairs")
      fmap shownPairs (fromSavedOf (restoreLayout raceOverviewCards (Just (saveLayout withGroups))))
        `shouldBe` Just []

    it "un emparejado guardado cuyas tarjetas no se tocan se descarta al leer" $
      fmap shownPairs (fromSavedOf (restoreLayout raceOverviewCards
          (Just (saveLayout withPairs { shownPairs = [apart, besides] }))))
        `shouldBe` Just [besides]

    it "los emparejados cuentan para ver igual, sin importar su orden ni el de sus ids" $
      map (sameShown withPairs)
        [ withPairs { shownPairs = [CardPair (WidgetId "lap-comparison") (WidgetId "live-timing")] }
        , withPairs { shownPairs = [] }
        ]
        `shouldBe` [True, False]

    it "lo guardado vuelve tal cual, en los dos layouts" $ do
      restoreLayout raceOverviewCards (Just (save moved)) `shouldBe` back moved raceSides
      restoreLayout qualyCards (Just (saveWith Map.empty qualyCards)) `shouldBe` back qualyCards Map.empty

    it "lo guardado pone solo el rectángulo y el lado: el resto y el orden son los de fábrica" $ do
      let hidden = map (\w -> w { widgetVisible = False }) raceOverviewCards
      restoreLayout hidden (Just (save (reverse moved)))
        `shouldBe` back (zipWith (\h m -> h { wcX = wcX m, wcY = wcY m, wcW = wcW m, wcH = wcH m }) hidden moved) raceSides

    it "el formato y la clave: un rectángulo por tarjeta, con su id" $ do
      let expected = decodeStrictText
            "[{\"savedId\":\"qualy-live-timing\",\"savedX\":0,\"savedY\":0,\"savedW\":120,\"savedH\":120,\"savedType\":\"LiveTiming\"}]"
      expected `shouldSatisfy` (/= (Nothing :: Maybe Value))
      decodeStrictText (saveWith (factoryControls qualyCards) qualyCards) `shouldBe` expected
      savedKey (LayoutId "race-overview") `shouldBe` "dashboardF1.layout.race-overview"

    it "solo Lap Comparison lleva lado, banda y modo, los de fábrica, y los escribe siempre" $ do
      raceSides `shouldBe` Map.singleton (WidgetId "lap-comparison") defaultControl
      defaultControl
        `shouldBe` CardControl
                     { ccSide = SideLeft, ccBand = False, ccMode = ModeAxisValues, ccLap = FastestLap
                     , ccCharts = channelsInOrder }
      factoryControls qualyCards `shouldBe` Map.empty
      let lapOnly  = filter ((== LapComparison) . widgetType) raceOverviewCards
          expected = decodeStrictText
            "[{\"savedId\":\"lap-comparison\",\"savedX\":60,\"savedY\":0,\"savedW\":60,\"savedH\":85,\"savedType\":\"LapComparison\",\
            \\"savedSide\":\"left\",\"savedBand\":false,\"savedMode\":\"axis-values\",\"savedLap\":\"fastest\",\
            \\"savedCharts\":[\"speed\",\"throttle\",\"brake\"]}]"
      expected `shouldSatisfy` (/= (Nothing :: Maybe Value))
      decodeStrictText (save lapOnly) `shouldBe` expected

    it "el lado guardado vuelve; sin él (guardado antes de que existiera), el de fábrica" $ do
      restoreLayout raceOverviewCards (Just (saveWith rightSides moved)) `shouldBe` back moved rightSides
      restoreLayout raceOverviewCards (Just (saveWith Map.empty moved)) `shouldBe` back moved raceSides

    it "la banda y el modo guardados vuelven; sin ellos (guardado antes de que existieran), los de fábrica" $ do
      let banded = lapCard (\c -> c { ccBand = True, ccMode = ModeValues }) rightSides
          noBand = T.replace ",\"savedBand\":true,\"savedMode\":\"values\"" "" (saveWith banded moved)
      restoreLayout raceOverviewCards (Just (saveWith banded moved)) `shouldBe` back moved banded
      noBand `shouldSatisfy` (not . T.isInfixOf "savedBand")
      restoreLayout raceOverviewCards (Just noBand) `shouldBe` back moved rightSides

    it "la regla de la vuelta guardada vuelve; sin ella (guardado antes de que existiera), la más rápida" $ do
      let partLap = lapCard (\c -> c { ccLap = PartLap 2 }) rightSides
          noLap   = T.replace ",\"savedLap\":\"part-2\"" "" (saveWith partLap moved)
      restoreLayout raceOverviewCards (Just (saveWith partLap moved)) `shouldBe` back moved partLap
      noLap `shouldSatisfy` (not . T.isInfixOf "savedLap")
      restoreLayout raceOverviewCards (Just noLap) `shouldBe` back moved rightSides

    it "las gráficas guardadas vuelven; sin ellas (guardado antes de que existieran) o sin ninguna, las tres" $ do
      let brakeOnly = lapCard (\c -> c { ccCharts = [Brake] }) rightSides
          saved     = saveWith brakeOnly moved
          noCharts  = T.replace ",\"savedCharts\":[\"brake\"]" "" saved
          noneLeft  = T.replace "[\"brake\"]" "[]" saved
      restoreLayout raceOverviewCards (Just saved) `shouldBe` back moved brakeOnly
      noCharts `shouldSatisfy` (not . T.isInfixOf "savedCharts")
      restoreLayout raceOverviewCards (Just noCharts) `shouldBe` back moved rightSides
      noneLeft `shouldSatisfy` T.isInfixOf "\"savedCharts\":[]"
      restoreLayout raceOverviewCards (Just noneLeft) `shouldBe` back moved rightSides

    it "un lado en una tarjeta que no es Lap Comparison se ignora" $
      restoreLayout raceOverviewCards
          (Just (saveWith (Map.insert (WidgetId "driver-stats") defaultControl { ccSide = SideRight } rightSides) moved))
        `shouldBe` back moved rightSides

    it "un lado, una banda, un modo, una vuelta o una gráfica ilegibles no se leen, y lo que no encaja no conserva nada" $
      map (restoreLayout raceOverviewCards . Just)
        [ T.replace "\"right\"" "\"up\"" (saveWith rightSides moved)
        , T.replace "\"savedBand\":false" "\"savedBand\":\"no\"" (saveWith rightSides moved)
        , T.replace "\"axis-values\"" "\"ejes\"" (saveWith rightSides moved)
        , T.replace "\"fastest\"" "\"part-0\"" (saveWith rightSides moved)
        , T.replace "\"throttle\"" "\"rpm\"" (saveWith rightSides moved)
        , saveWith rightSides (moving "lap-comparison" (60, 35, 60, 45))
        ]
        `shouldBe` replicate 6 Unfit

    it "no encaja si no se lee, si las tarjetas no son las de fábrica, si alguna queda bajo su mínimo, fuera o encima de otra" $
      map (restoreLayout raceOverviewCards . Just)
        [ "", "{", "null", "[]"
        , untyped (init raceOverviewCards)
        , untyped (raceOverviewCards <> [rectNamed "tyres" TyreStrategy (0, 0, 30, 20)])
        , untyped (init raceOverviewCards <> take 1 raceOverviewCards)
        , untyped (init raceOverviewCards <> [rectNamed "constructores" ConstructorStats (60, 90, 60, 30)])
        , save (moving "lap-comparison" (60, 35, 60, 45))
        , save (moving "constructor-stats" (70, 90, 60, 30))
        , save (moving "lap-comparison" (60, 0, 60, 95))
        ]
        `shouldBe` replicate 11 Unfit

    prop "todo lo que deja el arrastre se guarda y vuelve igual" $
      forAll reachableLayout (uncurry savedDropRoundTrips)

    it "la nota: con un layout, sin nombrarlo; con varios, todos por su nombre; sin ninguno, vacía" $ do
      unfitNote ["Qualy"]
        `shouldBe` "Volvió a la configuración predeterminada: lo guardado ya no encaja con el diseño de hoy. \
                   \(Pulsa para cerrar; el asterisco se queda hasta pulsar «✎ Editar layout».)"
      unfitNote ["Race Overview", "Qualy"]
        `shouldBe` "Race Overview y Qualy volvieron a la configuración predeterminada: lo guardado ya no encaja \
                   \con el diseño de hoy. \
                   \(Pulsa para cerrar; los asteriscos se quedan hasta pulsar «✎ Editar layout».)"
      T.takeWhile (/= ':') (unfitNote ["A", "B", "C"])
        `shouldBe` "A, B y C volvieron a la configuración predeterminada"
      unfitNote [] `shouldBe` ""

  describe "los layouts fijos de Pages.Dashboard" $ do
    it "los cinco widgets caben donde dicen estar" $
      filter (not . fitsAt) (raceOverviewCards <> qualyCards) `shouldBe` []

    it "clampToMin no cambia ninguno: los cinco respetan ya su ancho mínimo" $
      map clampToMin (raceOverviewCards <> qualyCards)
        `shouldBe` (raceOverviewCards <> qualyCards)

    it "ninguno baja de su alto mínimo" $
      filter (\w -> wcH w < minHeightFor (widgetType w))
          (raceOverviewCards <> qualyCards)
        `shouldBe` []

    it "Carrera: los cuatro caben, ninguno baja de sus mínimos y ningún par se encima" $ do
      filter (not . fitsAt) raceCards `shouldBe` []
      map clampToMin raceCards `shouldBe` raceCards
      let pairs = [ (widgetId a, widgetId b)
                  | (i, a) <- zip [0 :: Int ..] raceCards
                  , (j, b) <- zip [0 :: Int ..] raceCards
                  , i < j
                  , overlaps a b ]
      pairs `shouldBe` []

    it "Carrera: live timing a la izquierda, control y radio arriba a la derecha y el tiempo debajo" $
      map (\w -> (widgetType w, (wcX w, wcY w, wcW w, wcH w))) raceCards
        `shouldBe` [ (LiveTiming, (0, 0, 60, 120)), (RaceControlLog, (60, 0, 30, 40))
                   , (TeamRadioLog, (90, 0, 30, 40)), (TrackWeather, (60, 40, 60, 80)) ]

    it "ningún par de Race Overview se encima" $
      [ (widgetId a, widgetId b)
      | (i, a) <- zip [0 :: Int ..] raceOverviewCards
      , (j, b) <- zip [0 :: Int ..] raceOverviewCards
      , i < j
      , overlaps a b
      ] `shouldBe` []

    -- El hueco de 60,85 a 120,90 es deliberado (los huecos son legales desde el
    -- 2026-09-03) y existe para comprobar al encender el render que el lienzo NO
    -- lo rellena solo. Si desaparece de `Pages.Dashboard`, esa comprobación se
    -- pierde en silencio.
    it "Race Overview deja libre el hueco de debajo de lap-comparison" $
      filter (overlaps (rect Custom (60, 85, 60, 5))) raceOverviewCards
        `shouldBe` []

    -- Los mismos cinco rectángulos, ahora vistos por el lado que la página
    -- consume. Los dos casos de arriba dicen que los rectángulos son legales;
    -- este dice CUÁLES son, que es lo único que caza un 35 escrito donde iba
    -- un 30.
    it "los cinco slots traducen a su rectángulo" $
      map slotStyle (raceOverviewCards <> qualyCards)
        `shouldBe` map expectedSlot
             [ (  0,  0,  60,  90)
             , ( 60,  0,  60,  85)
             , (  0, 90,  60,  30)
             , ( 60, 90,  60,  30)
             , (  0,  0, 120, 120)
             ]

    it "las coordenadas caen todas en celda del imán" $
      let coords w = [wcX w, wcY w, wcW w, wcH w]
       in filter ((/= 0) . (`mod` 5)) (concatMap coords (raceOverviewCards <> qualyCards))
            `shouldBe` []

    -- Quién queda debajo del botón de plegar la cabecera, que es `fixed` en la
    -- esquina de la ventana. El caso vale por lo que NOMBRA: si mañana alguien
    -- mueve `lap-comparison` a x=55, el hueco se quedaría en un widget que ya no lo
    -- necesita y le faltaría al que sí, y eso no se ve compilando.
    it "solo lap-comparison y el live timing de Qualy tocan la esquina superior derecha" $
      map widgetId (filter touchesTopRight (raceOverviewCards <> qualyCards))
        `shouldBe` [WidgetId "lap-comparison", WidgetId "qualy-live-timing"]

    -- Las dos mitades de la condición, cada una por su lado: `live-timing`
    -- empieza arriba pero acaba en 60, y `constructor-stats` acaba en el borde
    -- derecho pero empieza abajo. Ninguno de los dos toca la esquina, y son los
    -- vecinos que la delatarían si la condición perdiera una de sus dos mitades.
    it "ni empezar arriba ni acabar a la derecha bastan por separado" $
      map touchesTopRight [rect LiveTiming (0, 0, 60, 90), rect ConstructorStats (60, 90, 60, 30)]
        `shouldBe` [False, False]

    it "el catálogo ofrece los ocho tipos, sin Custom" $ do
      length catalog `shouldBe` 8
      Custom `shouldNotSatisfy` (`elem` catalog)
      map widgetTypeLabel catalog
        `shouldBe` [ "Live Timing", "Lap Comparison", "Pilotos", "Constructores"
                   , "Tyre Strategy", "Control de carrera", "Tiempo", "Radio" ]

    it "los cuatro layouts de fábrica llenan el lienzo: no hay hueco para ningún tipo" $
      [firstHole (widgets Fixed.raceOverview) t | t <- catalog]
        `shouldBe` replicate 8 Nothing

    it "firstHole: lienzo vacío, el origen" $
      firstHole [] TyreStrategy `shouldBe` Just (0, 0)

    it "firstHole: pasa a la derecha de una tarjeta que ocupa el borde izquierdo" $
      firstHole [rect LapComparison (0, 0, 60, 120)] LiveTiming `shouldBe` Just (60, 0)

    it "firstHole: el ancho mínimo decide si cabe en el hueco que queda" $ do
      let ws = [rect LapComparison (0, 0, 100, 120)]
      firstHole ws LiveTiming `shouldBe` Nothing
      firstHole ws TyreStrategy `shouldBe` Just (100, 0)

    it "freshWidgetId no repite ningún id de los layouts de fábrica" $
      [ freshWidgetId t (widgets l) `elem` map widgetId (widgets l)
      | l <- [Fixed.raceOverview, Fixed.qualy, Fixed.strategy, Fixed.race]
      , t <- catalog ]
        `shouldBe` replicate 32 False

  describe "Common.OwnLayouts" $ do
    let ids = map (\(LayoutId i) -> i)
        entry i = head [ e | e <- startingLayouts, ownId e == LayoutId i ]
        layoutOf e = case ownLayout e of
          Just l  -> l
          Nothing -> error "ownLayout: plantilla desconocida"
        oldRace = "[{\"savedId\":\"lap-comparison\",\"savedX\":60,\"savedY\":0,\"savedW\":60,\"savedH\":85},\
                  \{\"savedId\":\"live-timing\",\"savedX\":0,\"savedY\":0,\"savedW\":60,\"savedH\":90},\
                  \{\"savedId\":\"driver-stats\",\"savedX\":0,\"savedY\":90,\"savedW\":60,\"savedH\":30},\
                  \{\"savedId\":\"constructor-stats\",\"savedX\":60,\"savedY\":90,\"savedW\":60,\"savedH\":30}]" :: T.Text
        oldQualy = "[{\"savedId\":\"qualy-live-timing\",\"savedX\":0,\"savedY\":0,\"savedW\":120,\"savedH\":120}]" :: T.Text
        (copy, withCopy) = addCopy (map ownId startingLayouts) (entry "race-overview")
                             startingLayouts
        renamed = renameOwn (ownId copy) ("M\237a" :: T.Text) withCopy

    it "sin nada guardado, las cuatro de hoy, cada una con su plantilla" $ do
      readOwnLayouts Nothing `shouldBe` startingLayouts
      map ownName startingLayouts `shouldBe` ["Race Overview", "Qualy", "Strategy", "Carrera"]
      ids (map ownId startingLayouts) `shouldBe` ["race-overview", "qualy", "strategy", "race"]
      map ownTemplate startingLayouts `shouldBe` map ownId startingLayouts

    it "lo guardado de hoy se lee igual con el layout de la pestaña que con el fijo" $ do
      let l = layoutOf (entry "race-overview")
          q = layoutOf (entry "qualy")
      restoreLayout (widgets l) (Just oldRace)
        `shouldBe` restoreLayout (widgets Fixed.raceOverview) (Just oldRace)
      restoreLayout (widgets l) (Just oldRace) `shouldNotBe` Unfit
      restoreLayout (widgets q) (Just oldQualy)
        `shouldBe` restoreLayout (widgets Fixed.qualy) (Just oldQualy)
      restoreLayout (widgets q) (Just oldQualy) `shouldNotBe` Unfit

    it "cada pestaña de hoy tiene las tarjetas de su layout fijo" $
      map (fmap widgets . ownLayout) startingLayouts
        `shouldBe` map (Just . widgets) [Fixed.raceOverview, Fixed.qualy, Fixed.strategy, Fixed.race]

    it "la lista vacía es vacía, y lo ilegible vuelve a la de hoy" $ do
      readOwnLayouts (Just "[]") `shouldBe` []
      readOwnLayouts (Just "{") `shouldBe` startingLayouts

    it "ida y vuelta con una copia renombrada" $ do
      map ownName renamed `shouldSatisfy` elem "M\237a"
      readOwnLayouts (Just (saveOwnLayouts renamed)) `shouldBe` renamed

    it "una plantilla desconocida se cae y de un id repetido se queda la primera" $ do
      let bad  = OwnLayout (LayoutId "layout-1") "X" (LayoutId "nada")
          dupe = (entry "qualy") { ownName = "Otra" }
      readOwnLayouts (Just (saveOwnLayouts (startingLayouts ++ [bad]))) `shouldBe` startingLayouts
      readOwnLayouts (Just (saveOwnLayouts (startingLayouts ++ [dupe]))) `shouldBe` startingLayouts

    it "el id nuevo es el menor layout-N libre" $ do
      freshLayoutId [] `shouldBe` LayoutId "layout-1"
      freshLayoutId [LayoutId "layout-1", LayoutId "layout-3"] `shouldBe` LayoutId "layout-2"

    it "añadir una copia o una plantilla pone la nueva al final" $ do
      copy `shouldBe` OwnLayout (LayoutId "layout-1") "Copia de «Race Overview»" (LayoutId "race-overview")
      last withCopy `shouldBe` copy
      length withCopy `shouldBe` 5
      let carrera = head [ t | t <- templates, templateName t == "Carrera" ]
          (fromT, withT) = addFromTemplate (map ownId startingLayouts) carrera startingLayouts
      ownName fromT `shouldBe` "Carrera"
      ownTemplate fromT `shouldBe` LayoutId "race"
      last withT `shouldBe` fromT

    it "renombrar y borrar solo tocan la suya" $ do
      renameOwn (ownId copy) "Z" withCopy
        `shouldBe` startingLayouts ++ [copy { ownName = "Z" }]
      deleteOwn (ownId copy) withCopy `shouldBe` startingLayouts
      deleteOwn (LayoutId "qualy") startingLayouts
        `shouldBe` filter ((/= LayoutId "qualy") . ownId) startingLayouts

    it "restablecer una copia de Strategy da las tarjetas de Strategy, de fábrica" $ do
      let (c, _) = addCopy (map ownId startingLayouts) (entry "strategy") startingLayouts
          l = layoutOf c
      fmap widgets (ownLayout c) `shouldBe` Just (widgets Fixed.strategy)
      atFactory l (factoryShown l) `shouldBe` True

    it "el texto de las tarjetas de cada plantilla" $
      map (templateCards . templateLayout) templates
        `shouldBe` [ "Live Timing, Lap Comparison, Pilotos y Constructores"
                   , "Live Timing"
                   , "Live Timing y Tyre Strategy"
                   , "Live Timing, Control de carrera, Radio y Tiempo" ]

  describe "Common.Origin" $ do
    it "cada procedencia tiene su valor de cabecera, y son distintos entre sí" $
      -- El orden es el del `Ord`, que es la escalera de mejor a peor: `recent` va
      -- entre las dos porque un dato que nadie quiso repetir es peor que uno recién
      -- traído y mejor que uno servido porque no hubo otra.
      map originLabel [minBound .. maxBound]
        `shouldBe` ["fresh", "recent", "cached", "sample"]

    it "lee el valor tal cual lo emite el backend" $
      map originFrom ["fresh", "recent", "cached", "sample"]
        `shouldBe` [Just Fresh, Just Recent, Just Cached, Just Sample]

    it "tolera espacios y mayúsculas de por medio" $
      map originFrom ["  CACHED ", "Sample", "FrEsH", " ReCeNt"]
        `shouldBe` [Just Cached, Just Sample, Just Fresh, Just Recent]

    it "no adivina: lo que no reconoce es Nothing" $
      map originFrom ["", "   ", "live", "cache", "dummy"]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing]

    it "el dato fresco no genera aviso, con hora o sin ella" $
      [originNotice Fresh Nothing, originNotice Fresh (Just "14:32")]
        `shouldBe` [Nothing, Nothing]

    it "el dato guardado avisa y lleva la hora dentro" $
      originNotice Cached (Just "14:32")
        `shouldBe` Just "Dato guardado: la fuente no responde ahora mismo (14:32)"

    it "el reciente NO dice que la fuente no responda, que es de lo que se trata" $
      -- Es la razón de existir del cuarto valor: con el backend frenándose a sí
      -- mismo, «la fuente no responde» sería falso la mayor parte del tiempo, y con
      -- él la única señal de fallo que tiene la página.
      originNotice Recent (Just "14:32")
        `shouldBe` Just "Dato reciente: no se ha vuelto a preguntar (14:32)"

    it "el reciente sin hora también avisa, y sin paréntesis vacío" $
      -- Mismo trato que el guardado, y del mismo sitio: el paréntesis es del hecho
      -- de estar guardado, no del motivo.
      [originNotice Recent Nothing, originNotice Recent (Just "  ")]
        `shouldBe` [ Just "Dato reciente: no se ha vuelto a preguntar"
                   , Just "Dato reciente: no se ha vuelto a preguntar"
                   ]

    it "el dato guardado sin hora sigue avisando, y sin paréntesis vacío" $
      [originNotice Cached Nothing, originNotice Cached (Just "  ")]
        `shouldBe` [ Just "Dato guardado: la fuente no responde ahora mismo"
                   , Just "Dato guardado: la fuente no responde ahora mismo"
                   ]

    it "el dato de ejemplo avisa siempre, y la hora no le añade nada" $
      [originNotice Sample Nothing, originNotice Sample (Just "14:32")]
        `shouldBe` [ Just "Datos de ejemplo: la fuente nunca ha respondido"
                   , Just "Datos de ejemplo: la fuente nunca ha respondido"
                   ]

    prop "originFrom es inversa de originLabel para todas" originRoundTrips
    prop "solo Fresh calla; los otros tres avisan siempre" onlyFreshIsSilent

  -- El segundo eje del módulo, y va aparte porque es una pregunta distinta: el
  -- peldaño dice qué sirvió el dato y la fuente de dónde salió. Las dos fuentes son
  -- complementarias —el feed publica mientras la sesión rueda y OpenF1 después—, así
  -- que ningún valor de un eje implica uno del otro.
  describe "Common.Origin — la fuente" $ do
    it "cada fuente tiene su valor de cabecera, y son distintos entre sí" $
      map sourceLabel [minBound .. maxBound] `shouldBe` ["feed", "openf1", "fastf1"]

    it "lee el valor tal cual lo emite el backend" $
      map sourceFrom ["feed", "openf1", "fastf1"] `shouldBe` [Just Feed, Just OpenF1, Just FastF1]

    it "tolera espacios y mayúsculas, como la procedencia" $
      map sourceFrom ["  FEED ", "OpenF1"] `shouldBe` [Just Feed, Just OpenF1]

    it "no adivina: lo que no reconoce es Nothing" $
      map sourceFrom ["", "   ", "open f1", "fast f1", "sample"]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing]

    -- Uno lo lee una máquina y el otro una persona; si coincidieran, el texto de la
    -- pantalla quedaría atado al valor del protocolo.
    it "el nombre que se lee no es el valor que viaja" $
      map sourceName [minBound .. maxBound] `shouldBe` ["Feed oficial", "OpenF1", "FastF1"]

    -- Los tres nombres los leen los dos extremos, así que clavarlos aquí es lo que
    -- impide renombrar uno de un lado y dejar al otro buscando el viejo.
    it "las tres cabeceras tienen nombres distintos, y son éstos" $
      [originHeader, fetchedAtHeader, sourceHeader]
        `shouldBe` ["X-Data-Origin", "X-Data-Fetched-At", "X-Data-Source"]

    prop "sourceFrom es inversa de sourceLabel para todas" sourceRoundTrips

  -- El nombre de cada cabecera vive dos veces —'Text' en 'Common.Origin', 'Symbol'
  -- en el tipo de Servant— y si divergen el widget no reconoce la cabecera y calla
  -- sin error. El primer caso es el que lo impide.
  describe "Provenance — procedencia en cabeceras" $ do
    it "los nombres del tipo de Servant son los de Common.Origin" $
      map T.pack [ symbolVal (Proxy :: Proxy OriginHeaderName)
                 , symbolVal (Proxy :: Proxy FetchedAtHeaderName)
                 , symbolVal (Proxy :: Proxy SourceHeaderName)
                 ]
        `shouldBe` [originHeader, fetchedAtHeader, sourceHeader]

    it "el dato fresco del feed lleva procedencia y fuente, y no el instante" $
      headersOf (withProvenance (Provenanced Fresh (Just Feed) Nothing liveTableFixture))
        `shouldBe` (Header "fresh", MissingHeader, Header "feed")

    it "el dato fresco de OpenF1 dice que es de OpenF1, con la misma procedencia" $
      -- La mitad que hace falta la cabecera: los dos peldaños son `fresh` y sin
      -- ella la página no puede distinguir la sesión en marcha de la terminada.
      headersOf
        (withProvenance (Provenanced Fresh (Just OpenF1) Nothing namelessTableFixture))
        `shouldBe` (Header "fresh", MissingHeader, Header "openf1")

    it "el dato guardado lleva la procedencia, el instante y la fuente que tenía" $
      -- La fuente sale de la caja de la cache, no se adivina: lo guardado conserva
      -- de dónde salió, o el tooltip afirmaría una fuente que no es.
      headersOf
        (withProvenance (Provenanced Cached (Just OpenF1) (Just fetchInstant) liveTableFixture))
        `shouldBe` (Header "cached", Header "2026-09-11T14:03:22Z", Header "openf1")

    it "lo que sale de FastF1 dice que es de FastF1; el ejemplo no lleva fuente" $
      ( headersOf (withProvenance (Provenanced Fresh (Just FastF1) Nothing Comparison.dummy))
      , headersOf (withProvenance (Provenanced Sample Nothing Nothing Comparison.dummy))
      )
        `shouldBe` ( (Header "fresh", MissingHeader, Header "fastf1")
                   , (Header "sample", MissingHeader, MissingHeader) )

    it "la parrilla también: la de FastF1 dice que es de FastF1, y el ejemplo no lleva fuente" $
      ( headersOf (withProvenance (Provenanced Fresh (Just FastF1) Nothing Drivers.dummy) :: Drivers.DriversResponse)
      , headersOf (withProvenance (Provenanced Sample Nothing Nothing Drivers.dummy) :: Drivers.DriversResponse)
      )
        `shouldBe` ( (Header "fresh", MissingHeader, Header "fastf1")
                   , (Header "sample", MissingHeader, MissingHeader) )

    it "el reciente viaja como lo guardado, pero con su propio sello" $
      -- Lo que el cuarto sello cambia en el cable es solo la primera cabecera: el
      -- instante y la fuente son los de lo guardado, porque es lo guardado.
      headersOf
        (withProvenance (Provenanced Recent (Just OpenF1) (Just fetchInstant) liveTableFixture))
        `shouldBe` (Header "recent", Header "2026-09-11T14:03:22Z", Header "openf1")

    it "el dato de ejemplo no lleva instante ni fuente, porque no tuvo ninguno" $
      headersOf (withProvenance (Provenanced Sample Nothing Nothing namelessTableFixture))
        `shouldBe` (Header "sample", MissingHeader, MissingHeader)

    it "el cuerpo es la tabla entera, sesión incluida y sin tocar" $
      -- El envoltorio viaja en el CUERPO y no en cabeceras (2026-09-13 (d)), así
      -- que `withProvenance` no puede tocarlo: lo que entra sale.
      getResponse
        (withProvenance (Provenanced Cached (Just Feed) (Just fetchInstant) liveTableFixture))
        `shouldBe` liveTableFixture

    it "el instante sale en UTC y sin fracción de segundo" $
      fetchedAtText fetchInstant `shouldBe` "2026-09-11T14:03:22Z"

  -- La clave de sesión: una sola forma escrita para cada sesión, porque el microservicio
  -- carga dos veces la misma si le llegan dos formas.
  describe "Common.Session" $ do
    let key y r c = Just (SessionKey y r c)
        anyKey =
          SessionKey <$> choose (1950, 9999) <*> choose (1, 99) <*> elements [minBound .. maxBound]

    it "los siete códigos son los de FastF1, en el orden del tipo" $
      map sessionCodeText [minBound .. maxBound]
        `shouldBe` ["FP1", "FP2", "FP3", "SQ", "S", "Q", "R"]

    it "un código se lee con cualquier mayúscula; SS (2023) y lo demás, no" $ do
      map readSessionCode ["fp2", "Fp2", "sq", "r"] `shouldBe` map Just [Practice2, Practice2, SprintQualifying, Race]
      map readSessionCode ["SS", "FP4", "", "Race", " R"] `shouldBe` replicate 5 Nothing

    it "lee la clave con el código en cualquier mayúscula y la ronda con o sin cero" $
      map readSessionKey ["2026-20-R", "2026-20-r", "2026-5-FP2", "2026-05-fp2", "2026-2-SQ"]
        `shouldBe` [ key 2026 20 Race, key 2026 20 Race, key 2026 5 Practice2, key 2026 5 Practice2
                   , key 2026 2 SprintQualifying ]

    it "la escribe siempre igual: código en mayúsculas y ronda sin ceros" $
      map (fmap renderSessionKey . readSessionKey) ["2026-20-r", "2026-05-fp2", "2026-13-q"]
        `shouldBe` map Just ["2026-20-R", "2026-5-FP2", "2026-13-Q"]

    it "rechaza lo que no es una clave" $
      map readSessionKey
        [ "", "latest", "2026-20", "2026-20-R-1", "26-20-R", "12026-20-R", "1949-1-R", "2026-0-R"
        , "2026-00-R", "2026-100-R", "2026-20-SS", "2026--R", "2026- 20-R", "2026-20-R ", "2026-x-R"
        , "2026-99999999999999999999-R" ]
        `shouldBe` replicate 16 Nothing

    prop "leer lo escrito devuelve la misma clave" $
      forAll anyKey $ \k -> readSessionKey (renderSessionKey k) === Just k

    it "la dirección da la sesión de ?sesion=, junto a otros parámetros y antes de #" $
      map sessionFromUrl
        [ "http://127.0.0.1:3000/?sesion=2026-20-R"
        , "http://127.0.0.1:3000/?retraso=0:41&sesion=2026-13-q#arriba"
        , "http://127.0.0.1:3000/?sesion=2026-13-Q&sesion=2026-20-R"
        ]
        `shouldBe` [key 2026 20 Race, key 2026 13 Qualifying, key 2026 13 Qualifying]

    it "sin ?sesion=, vacío o con lo que no es una clave, nada" $
      map sessionFromUrl
        [ "http://127.0.0.1:3000/"
        , "http://127.0.0.1:3000/?sesion"
        , "http://127.0.0.1:3000/?sesion="
        , "http://127.0.0.1:3000/?sesion=latest"
        , "http://127.0.0.1:3000/?session=2026-20-R"
        ]
        `shouldBe` replicate 5 Nothing

    it "la clave viaja como se escribe, y lo que no es una clave no se lee" $ do
      encode (SessionKey 2026 17 Race) `shouldBe` "\"2026-17-R\""
      (eitherDecode "\"2026-17-q\"" :: Either String SessionKey) `shouldBe` Right (SessionKey 2026 17 Qualifying)
      isLeft (eitherDecode "\"latest\"" :: Either String SessionKey) `shouldBe` True

    it "una sesión ha empezado desde su hora de inicio, incluida" $
      map (\now -> sessionStarted now (SeasonSession (SessionKey 2026 17 Race) 1791720000)) [1791719999, 1791720000]
        `shouldBe` [False, True]

  describe "Common.Session (el selector)" $ do
    let ssn r c t = SeasonSession (SessionKey 2026 r c) t
        gp r name ts = SeasonRace r name [ssn r c t | (c, t) <- zip [Qualifying, Race] ts]
        season = [gp 21 "Las Vegas Grand Prix" [300, 400], gp 19 "Mexico City Grand Prix" [100, 110],
                  gp 20 "São Paulo Grand Prix" [200, 210], gp 22 "Qatar Grand Prix" [500, 600]]
        rounds = map (raceRound . fst)
    it "la lista, del más reciente al primero, hasta el primero con algo sin empezar" $ do
      rounds (selectorRaces 350 Nothing Nothing season) `shouldBe` [21, 20, 19]
      rounds (selectorRaces 250 Nothing Nothing season) `shouldBe` [21, 20, 19]
      rounds (selectorRaces 700 Nothing Nothing season) `shouldBe` [22, 21, 20, 19]
      rounds (selectorRaces 50 Nothing Nothing season) `shouldBe` [19]

    it "cada botón dice si su sesión empezó, si es la elegida y si es la que rueda" $
      lookup 21 [ (raceRound r, ps)
                | (r, ps) <- selectorRaces 450 (Just (SessionKey 2026 20 Race)) (Just (SessionKey 2026 21 Race)) season ]
        `shouldBe` Just [ SessionPick (SessionKey 2026 21 Qualifying) True False False
                        , SessionPick (SessionKey 2026 21 Race) True False True ]

    it "la elegida y la que rueda pueden ser la misma" $
      lookup 21 [ (raceRound r, ps)
                | (r, ps) <- selectorRaces 450 (Just (SessionKey 2026 21 Race)) (Just (SessionKey 2026 21 Race)) season ]
        `shouldBe` Just [ SessionPick (SessionKey 2026 21 Qualifying) True False False
                        , SessionPick (SessionKey 2026 21 Race) True True True ]

    it "la que rueda: la última empezada si el directo rueda y su tipo casa" $ do
      let directo st n = Just raceSessionFixture {siName = n, siState = Just (StateReading st Heard)}
      map (\st -> rollingKey 450 season (directo st "Race")) [SessionStarted, SessionRedFlag, SessionChequered]
        `shouldBe` replicate 3 (Just (SessionKey 2026 21 Race))
      [ rollingKey 450 season (directo SessionFinalised "Race")
        , rollingKey 450 season (directo SessionInactive "Race")
        , rollingKey 450 season (directo SessionStarted "Qualifying")
        , rollingKey 450 season Nothing ]
        `shouldBe` replicate 4 Nothing

    it "avisos y tiempo: la elegida que rueda es el directo; otra, la elegida; sin elegida, el directo" $ do
      let rueda = Just (SessionKey 2026 21 Race)
          otra  = Just (SessionKey 2026 20 Race)
      fetchedSession rueda rueda `shouldBe` Nothing
      fetchedSession otra rueda `shouldBe` otra
      fetchedSession otra Nothing `shouldBe` otra
      fetchedSession Nothing rueda `shouldBe` Nothing
      fetchedSession Nothing Nothing `shouldBe` Nothing

    it "el diferido de la elegida: solo si es la que rueda, o sin elegida si rueda alguna" $ do
      let rueda = Just (SessionKey 2026 21 Race)
          otra  = Just (SessionKey 2026 20 Race)
      deferrable Nothing [Nothing, Nothing] `shouldBe` False
      deferrable Nothing [rueda, Nothing] `shouldBe` True
      deferrable Nothing [Nothing, rueda] `shouldBe` True
      deferrable rueda [Nothing, rueda] `shouldBe` True
      deferrable rueda [rueda, Nothing] `shouldBe` True
      deferrable otra [rueda, rueda] `shouldBe` False
      deferrable otra [Nothing, Nothing] `shouldBe` False
      chosenDelay rueda [rueda, Nothing] 41 `shouldBe` 41
      chosenDelay otra [rueda, rueda] 41 `shouldBe` 0
      chosenDelay Nothing [rueda, rueda] 41 `shouldBe` 0
      chosenDelay rueda [Nothing, Nothing] 41 `shouldBe` 0

    it "el botón: el título; si no, la elegida con su gran premio; si no, su clave; sin elegida, «Elegir sesión»" $ do
      selectorLabel "São Paulo Grand Prix · Interlagos · Race" Nothing season
        `shouldBe` "São Paulo Grand Prix · Interlagos · Race"
      selectorLabel "" (Just (SessionKey 2026 19 Race)) season `shouldBe` "Mexico City Grand Prix · R"
      selectorLabel "" (Just (SessionKey 2026 30 Race)) season `shouldBe` "2026-30-R"
      selectorLabel "" (Just (SessionKey 2026 20 Race)) [] `shouldBe` "2026-20-R"
      selectorLabel "" Nothing season `shouldBe` "Elegir sesión"
      selectorLabel "" Nothing [] `shouldBe` "Elegir sesión"

    it "la query con la sesión puesta o quitada, lo demás en su orden" $ do
      queryWith (Just (SessionKey 2026 19 Race)) "?retraso=0&sesion=2026-20-R" `shouldBe` "?retraso=0&sesion=2026-19-R"
      queryWith Nothing "?retraso=0&sesion=2026-20-R" `shouldBe` "?retraso=0"
      queryWith (Just (SessionKey 2026 19 Race)) "" `shouldBe` "?sesion=2026-19-R"
      queryWith Nothing "?sesion=2026-20-R" `shouldBe` ""
      queryWith Nothing "?sesiones=2&retraso=0" `shouldBe` "?sesiones=2&retraso=0"

  -- La temporada de Jolpica para la página, con la respuesta real de dos carreras.
  describe "Handler.Season.Helper.withFastF1Names" $ do
    let race n name = SeasonRace n name []
    it "el nombre de FastF1 por ronda; la que no trae, el de Jolpica" $
      map raceName
          (withFastF1Names
             [FastF1Event 16 "Bahrain Grand Prix", FastF1Event 20 "São Paulo Grand Prix"]
             [race 16 "Bahrain Grand Prix in Malaysia", race 20 "Brazilian Grand Prix", race 21 "Las Vegas Grand Prix"])
        `shouldBe` ["Bahrain Grand Prix", "São Paulo Grand Prix", "Las Vegas Grand Prix"]

    it "sin calendario de FastF1, o con un nombre vacío, los de Jolpica" $ do
      withFastF1Names [] [race 20 "Brazilian Grand Prix"] `shouldBe` [race 20 "Brazilian Grand Prix"]
      withFastF1Names [FastF1Event 20 ""] [race 20 "Brazilian Grand Prix"] `shouldBe` [race 20 "Brazilian Grand Prix"]

    it "lee la respuesta del microservicio" $
      eitherDecode (encode [object ["round" .= (20 :: Int), "name" .= ("São Paulo Grand Prix" :: T.Text)]])
        `shouldBe` Right [FastF1Event 20 "São Paulo Grand Prix"]

  describe "Handler.Season.Helper.seasonYear" $
    it "el año de la primera sesión; sin sesiones, ninguno" $ do
      seasonYear [SeasonRace 1 "Australian Grand Prix" [], SeasonRace 2 "Chinese Grand Prix"
                    [SeasonSession (SessionKey 2026 2 Race) 1000]]
        `shouldBe` Just 2026
      seasonYear [SeasonRace 1 "Australian Grand Prix" []] `shouldBe` Nothing
      seasonYear [] `shouldBe` Nothing

  describe "Handler.Season.Helper" $ do
    let season = seasonRaces <$> readJolpica jolpicaRaces
        startsOf = map (\r -> (raceRound r, raceName r, map (renderSessionKey . ssnKey) (raceSessions r)))

    it "cada gran premio con su ronda, su nombre y sus sesiones en orden de hora" $
      startsOf <$> season
        `shouldBe` Right
          [ (17, "Singapore Grand Prix", ["2026-17-FP1", "2026-17-SQ", "2026-17-S", "2026-17-Q", "2026-17-R"])
          , (18, "United States Grand Prix", ["2026-18-FP1", "2026-18-FP2", "2026-18-FP3", "2026-18-Q", "2026-18-R"])
          ]

    it "la hora de inicio va en segundos desde 1970, UTC" $
      map ssnStart . raceSessions <$> (listToMaybe =<< either (const Nothing) Just season)
        `shouldBe` Just [1791534600, 1791549000, 1791622800, 1791637200, 1791720000]

    it "la temporada ha empezado desde la primera sesión, incluida (la P1 de Singapur)" $
      (\races -> map (`seasonHasStarted` races) [atUtc 9 8 29, atUtc 9 8 30]) <$> readJolpica jolpicaRaces
        `shouldBe` Right [False, True]

    it "una temporada sin carreras no ha empezado" $
      seasonHasStarted (atUtc 9 8 30) [] `shouldBe` False

    it "la temporada viaja y se vuelve a leer igual" $
      (season >>= \s -> (,) s <$> eitherDecode (encode s)) `shouldSatisfy` either (const False) (uncurry (==))

    it "el nombre de cada sesión es el del feed" $
      map feedName [minBound .. maxBound]
        `shouldBe` ["Practice 1", "Practice 2", "Practice 3", "Sprint Qualifying", "Sprint", "Qualifying", "Race"]

    it "la ruta es /api/season" $
      seasonPath `shouldBe` "/api/season"

  -- Sin la barra final Jolpica contesta 301 a las clasificaciones, y el cliente lo sigue.
  describe "Handler.Historical.Manager.standingsUrl" $ do
    it "la temporada en curso, con la barra final" $
      renderUrl (standingsUrl ["current"] "driverStandings")
        `shouldBe` "https://api.jolpi.ca/ergast/f1/current/driverStandings/"

    it "tras una ronda, con la barra final" $
      renderUrl (standingsUrl ["2026", "15"] "constructorStandings")
        `shouldBe` "https://api.jolpi.ca/ergast/f1/2026/15/constructorStandings/"

  -- A qué ronda van las clasificaciones de una sesión: como se llegaba a ella.
  describe "Handler.Historical.Helper (la ronda)" $ do
    it "sin ?session=, la temporada a hoy" $
      resolveStandings Nothing `shouldBe` Right StandingsToday

    it "la carrera, tras su ronda; cualquier otra sesión, tras la anterior" $
      map (resolveStandings . Just) ["2026-13-R", "2026-13-r", "2026-13-FP1", "2026-13-Q", "2026-13-SQ", "2026-13-S"]
        `shouldBe` map Right
          [ StandingsAfter 2026 13, StandingsAfter 2026 13, StandingsAfter 2026 12
          , StandingsAfter 2026 12, StandingsAfter 2026 12, StandingsAfter 2026 12 ]

    it "lo que no es carrera en la ronda 1 va tras la 0, antes de la primera" $
      (resolveStandings (Just "2026-1-FP1"), resolveStandings (Just "2026-1-R"))
        `shouldBe` (Right (StandingsAfter 2026 0), Right (StandingsAfter 2026 1))

    it "vacío, con el mismo rechazo que las demás áreas" $
      resolveStandings (Just "")
        `shouldBe` Left (BadRequest "session está vacío: omítelo para usar la sesión por defecto")

    it "latest o lo que no es una clave, 400 con la forma pedida" $
      map (resolveStandings . Just) ["latest", "2026-13"]
        `shouldBe` map (Left . BadRequest . ("session no es una clave AÑO-RONDA-SESIÓN (p. ej. 2026-13-R): " <>))
          ["latest", "2026-13"]

    it "la ruta lleva la sesión, u omitida" $
      (historicalPathFor Nothing, historicalPathFor (Just "2026-13-R"))
        `shouldBe` ("/api/historical", "/api/historical?session=2026-13-R")

  -- Lo guardado se sirve sin volver a Jolpica durante los diez minutos de su max-age.
  describe "Handler.Historical.Helper (lo guardado)" $ do
    let at = raceStartsAt
        later s = addUTCTime s at
    it "diez minutos" $
      historicalFreshFor `shouldBe` 600

    it "la de hoy, mientras tiene menos de diez minutos; sin nada guardado, a Jolpica" $ do
      map (\s -> keptToday (later s) (Just (at, "ab"))) [0, 599, 600, 3600]
        `shouldBe` [Just "ab", Just "ab", Nothing, Nothing]
      keptToday at (Nothing :: Maybe (UTCTime, String)) `shouldBe` Nothing

    it "la de una ronda con filas, siempre; la vacía, mientras tiene menos de diez minutos" $ do
      map (\s -> keptStandings (later s) (at, "ab")) [0, 600, 86400 * 365]
        `shouldBe` [Just "ab", Just "ab", Just "ab"]
      map (\s -> keptStandings (later s) (at, "")) [0, 599, 600]
        `shouldBe` [Just "", Just "", Nothing]

    it "lo de hoy cuando falla o viene vacía: lo guardado; sin nada, el fallo o la lista vacía, nunca un ejemplo" $ do
      let kept = Just (at, "viejo")
          none = Nothing :: Maybe (UTCTime, String)
      servedToday kept (Right "nuevo" :: Either Int String) `shouldBe` Right "nuevo"
      servedToday none (Right "nuevo" :: Either Int String) `shouldBe` Right "nuevo"
      servedToday kept (Right "" :: Either Int String) `shouldBe` Right "viejo"
      servedToday none (Right "" :: Either Int String) `shouldBe` Right ""
      servedToday kept (Left 1 :: Either Int String) `shouldBe` Right "viejo"
      servedToday none (Left 1 :: Either Int String) `shouldBe` Left 1

  describe "Common.TyreStrategy.carriesStints" $ do
    it "sin sesión elegida y sin stints, solo la tabla del feed" $
      map (\s -> carriesStints False s []) [Just Feed, Just OpenF1, Just FastF1, Nothing]
        `shouldBe` [True, False, False, False]

    it "sin sesión elegida, una tabla que trae stints, venga de donde venga" $
      map (\s -> carriesStints False s [carStint "16" "HARD" 1 5]) [Just Feed, Just OpenF1, Just FastF1, Nothing]
        `shouldBe` replicate 4 True

    it "con una sesión elegida, venga de donde venga" $
      map (\s -> carriesStints True s []) [Just Feed, Just OpenF1, Just FastF1, Nothing]
        `shouldBe` replicate 4 True

  describe "Common.Session.notRunYet" $ do
    it "con una sesión elegida, sin filas es que aún no se ha corrido" $
      (notRunYet True ([] :: [Int]), notRunYet True [1 :: Int]) `shouldBe` (True, False)

    it "sin sesión elegida nunca, tenga filas o no" $
      (notRunYet False ([] :: [Int]), notRunYet False [1 :: Int]) `shouldBe` (False, False)

  describe "Common.Session.notRunShown" $ do
    it "mientras no ha llegado nada no es «sin correr», aunque haya sesión elegida" $
      (notRunShown True (Nothing :: Maybe [Int]), notRunShown False (Nothing :: Maybe [Int]))
        `shouldBe` (False, False)

    it "con algo llegado, lo mismo que notRunYet" $
      [notRunShown c (Just rows) | c <- [True, False], rows <- [[], [1 :: Int]]]
        `shouldBe` [notRunYet c rows | c <- [True, False], rows <- [[], [1 :: Int]]]

  -- La sesión de la página, de la dirección a lo que pide cada tarjeta.
  describe "Common.Route.livePathFor y Common.Session.sessionQuery" $ do
    it "sin sesión elegida, el directo sin parámetros" $
      livePathFor (sessionQuery (sessionFromUrl "http://x/?retraso=0")) `shouldBe` "/api/live"

    it "con ?sesion= en la dirección, la misma clave escrita de una sola forma" $
      livePathFor (sessionQuery (sessionFromUrl "http://x/?retraso=0&sesion=2026-20-r"))
        `shouldBe` "/api/live?session=2026-20-R"

    it "un ?sesion= que no es una clave pide como sin elegir" $
      map (livePathFor . sessionQuery . sessionFromUrl) ["http://x/?sesion=latest", "http://x/?sesion="]
        `shouldBe` ["/api/live", "/api/live"]

  -- El ?session= de /api/live: la clave de una sesión pasada, o nada.
  describe "Handler.Query.Helper.sessionKeyParam" $ do
    it "sin él, nada; con una clave, la clave con cualquier mayúscula" $
      (sessionKeyParam Nothing, sessionKeyParam (Just "2026-19-r"))
        `shouldBe` (Right Nothing, Right (Just (SessionKey 2026 19 Race)))

    it "vacío, latest o lo que no es una clave, el rechazo de Historical" $
      map (sessionKeyParam . Just) ["", "latest", "2026-13"]
        `shouldBe` map (fmap (const Nothing)) (map (resolveStandings . Just) ["", "latest", "2026-13"])

  -- De AÑO-RONDA-SESIÓN a la session_key de OpenF1: el nombre y el día UTC de Jolpica,
  -- sin canceladas (medido en la 149: 115 de 115).
  describe "Common.Session.latestStartedKey" $ do
    let season =
          [ SeasonRace 20 "Brazilian Grand Prix"
              [SeasonSession (SessionKey 2026 20 Qualifying) 1000, SeasonSession (SessionKey 2026 20 Race) 2000]
          , SeasonRace 21 "Las Vegas Grand Prix" [SeasonSession (SessionKey 2026 21 Practice1) 3000]
          ]
        named n = Just raceSessionFixture {siName = n}
    it "la última que empezó, si su tipo es el de la tabla" $
      latestStartedKey 2500 season (named "Race") `shouldBe` Just (SessionKey 2026 20 Race)

    it "el inicio cuenta como empezada; antes, la anterior" $
      map (\now -> latestStartedKey now season (named "Qualifying")) [1999, 2000]
        `shouldBe` [Just (SessionKey 2026 20 Qualifying), Nothing]

    it "la tabla aún de la carrera y el calendario ya en la FP1 siguiente: ninguna" $
      latestStartedKey 3500 season (named "Race") `shouldBe` Nothing

    it "sin sesión en la tabla, sin calendario o sin ninguna empezada: ninguna" $
      [latestStartedKey 2500 season Nothing, latestStartedKey 2500 [] (named "Race"), latestStartedKey 500 season (named "Race")]
        `shouldBe` [Nothing, Nothing, Nothing]

  describe "Handler.Live.Helper.matchSession" $ do
    it "São Paulo, carrera: 2026-20-R es la 11412" $
      lsKey <$> matchSession (SessionKey 2026 20 Race) [saoPaulo] listedSaoPaulo `shouldBe` Just 11412

    it "la FP1 y la clasificación del sprint del mismo día se separan por el nombre" $
      map (fmap lsKey . (\c -> matchSession (SessionKey 2026 4 c) [saoPaulo, miami] listedMiami))
          [Practice1, SprintQualifying, Sprint, Qualifying]
        `shouldBe` [Just 401, Just 402, Just 403, Just 404]

    it "otra hora el mismo día casa: la carrera de Miami, 20:00 en Jolpica y 17:00 en OpenF1" $
      lsKey <$> matchSession (SessionKey 2026 4 Race) [saoPaulo, miami] listedMiami
        `shouldBe` Just 405

    it "el mismo nombre otro día no casa" $
      matchSession (SessionKey 2026 20 Race) [saoPaulo] [listed 11412 False "Race" (utcAt 2026 11 11 17 0)]
        `shouldBe` Nothing

    it "una cancelada no cuenta, y dos que casan no se eligen" $
      ( lsKey <$> matchSession (SessionKey 2026 20 Race) [saoPaulo]
          [listed 1 True "Race" (utcAt 2026 11 8 17 0), listed 2 False "Race" (utcAt 2026 11 8 17 0)]
      , matchSession (SessionKey 2026 20 Race) [saoPaulo]
          [listed 1 False "Race" (utcAt 2026 11 8 17 0), listed 2 False "Race" (utcAt 2026 11 8 17 0)] )
        `shouldBe` (Just 2, Nothing)

    it "sin la ronda o sin la sesión en Jolpica, nada" $
      ( matchSession (SessionKey 2026 21 Race) [saoPaulo] listedSaoPaulo
      , matchSession (SessionKey 2026 20 Practice2) [saoPaulo] listedSaoPaulo )
        `shouldBe` (Nothing, Nothing)

    it "la lista de un año lee la clave y si se canceló; sin la marca, no cancelada" $
      map (\l -> (lsKey l, lsCancelled l, osName (lsSession l)))
          <$> (eitherDecodeStrict openF1YearSessions :: Either String [Of1Listed])
        `shouldBe` Right [(11412, False, "Race"), (9999, True, "Race")]

  -- Los stints de una sesión pasada (2026-11-14 (a)), con lo medido en la 151.
  describe "Handler.Live.Helper.pastStints" $ do
    it "lo que da el microservicio se lee, compuesto nulo y vida nula incluidos" $
      (\f -> (fsComplete f, length (fsStints f), map osAge (fsStints f)))
          <$> (eitherDecodeStrict fastF1StintsJson :: Either String FastF1Stints)
        `shouldBe` Right (False, 2, [0, 0])

    it "Australia: FastF1 entera, la suya y se guarda; OpenF1 ni se pregunta" $
      (needsOpenF1Stints (Just australiaWhole), pastStints (Just australiaWhole) Nothing)
        `shouldBe` (False, (fsStints australiaWhole, True))

    it "México: FastF1 cortada, los de OpenF1 y se guarda" $
      (needsOpenF1Stints (Just mexicoCut), pastStints (Just mexicoCut) (Just openMexico))
        `shouldBe` (True, (openMexico, True))

    it "México sin OpenF1: los de FastF1 cortados, y no se guarda" $
      pastStints (Just mexicoCut) Nothing `shouldBe` (fsStints mexicoCut, False)

    it "OpenF1 sin stints cuenta como no contestar" $
      pastStints (Just mexicoCut) (Just []) `shouldBe` (fsStints mexicoCut, False)

    it "FastF1 sin contestar: los de OpenF1, sin guardar; sin ninguno, vacío" $
      ( needsOpenF1Stints Nothing
      , pastStints Nothing (Just openMexico)
      , pastStints Nothing Nothing )
        `shouldBe` (True, (openMexico, False), ([], False))

  -- Lo guardado a medias (2026-11-18 (n)): con FastF1 sin contestar, la tabla de OpenF1 se
  -- guarda y la siguiente vez solo se pregunta a FastF1.
  describe "Handler.Live.Helper.pastKeep y settlePending" $ do
    let drivers = [Of1Driver 1 "VER" "Red Bull Racing", Of1Driver 4 "NOR" "McLaren"]
        entries = map driverEntryOf drivers
        tableWith s = LiveTable Nothing [] s NextUnknown Nothing
        halfKept s = PastPending (utcAt 2026 11 18 21 41) (tableWith s) entries
    it "entera, para siempre; con FastF1 sin contestar, a medias con sus pilotos; cortada sin OpenF1, nada" $
      [ pastKeep drivers (Just australiaWhole) Nothing
      , pastKeep drivers (Just mexicoCut) (Just openMexico)
      , pastKeep drivers Nothing (Just openMexico)
      , pastKeep drivers Nothing Nothing
      , pastKeep drivers (Just mexicoCut) Nothing
      ]
        `shouldBe` [KeepWhole, KeepWhole, KeepPending entries, KeepPending entries, KeepNone]

    it "a medias: sin contestar sigue igual; entera, con los stints de FastF1; cortada, con los de OpenF1" $ do
      let open = assembleStints drivers openMexico
      [ settlePending Nothing (halfKept open)
        , settlePending (Just australiaWhole) (halfKept open)
        , settlePending (Just mexicoCut) (halfKept open)
        ]
        `shouldBe` [ StillPending
                   , Settled (tableWith (assembleStints drivers (fsStints australiaWhole)))
                   , Settled (tableWith open)
                   ]

    it "a medias, cortada y sin stints de OpenF1: se vuelve a pedir todo" $
      settlePending (Just mexicoCut) (halfKept []) `shouldBe` Dropped

    prop "un piloto pasa al tipo de common y vuelve igual" $ \(NonNegative n) acronym team ->
      let d = Of1Driver n (T.pack acronym) (T.pack team)
      in entryDriverOf1 (driverEntryOf d) === Just d

  -- La tabla de una sesión pasada de FastF1 (2026-11-14 (c), (g) y (h)): lo que da el
  -- microservicio, con la forma que lee 'assembleRows'.
  describe "Handler.Live.Helper (la tabla de FastF1)" $ do
    it "la sesión: el tipo por el código, el nombre y el gran premio de FastF1, Finalizada deducida" $
      (\i -> let s = fastf1Session (SessionKey 2026 20 Race) i
             in (siType s, siName s, siMeeting s, siState s, siCircuit s))
          <$> (eitherDecodeStrict (TE.encodeUtf8 fastF1SessionJson) :: Either String FastF1Session)
        `shouldBe` Right ("Race", "Race", "São Paulo Grand Prix", Just (StateReading SessionFinalised Derived), Nothing)

    it "sin Finished (cortada o aún no corrida), sin estado" $
      siState (fastf1Session (SessionKey 2026 21 Race) (FastF1Session "Las Vegas Grand Prix" "Race" False))
        `shouldBe` Nothing

    it "los siete códigos dan los tres tipos del feed" $
      map sessionTypeOf [minBound .. maxBound]
        `shouldBe` ["Practice", "Practice", "Practice", "Qualifying", "Race", "Qualifying", "Race"]

    it "las vueltas: el tiempo a segundos, sin tiempo ninguno, y un coche que no es un número se omite" $
      mapMaybe fastf1Lap
          <$> (eitherDecodeStrict fastF1LapsJson :: Either String [FastF1Lap])
        `shouldBe` Right [Of1Lap 1 5 (Just 83.456), Of1Lap 44 6 Nothing, Of1Lap 16 7 (Just 59.5)]

    it "la parrilla con la forma de OpenF1, en su orden" $
      mapMaybe rawDriverOf1 (decodeDrivers driverGrid)
        `shouldBe` [Of1Driver 1 "NOR" "McLaren", Of1Driver 3 "VER" "Red Bull Racing", Of1Driver 16 "LEC" "Ferrari"]

    it "las posiciones salen del orden de la clasificación" $
      map (\p -> (opNumber p, opPosition p)) . orderedPositions
          <$> (eitherDecodeStrict fastF1ResultsJson :: Either String [Of1Result])
        `shouldBe` Right [(3, 1), (1, 2), (16, 3)]

    it "la tabla entera: posición por el orden, huecos de la clasificación, última vuelta de las vueltas" $
      let results = either error id (eitherDecodeStrict fastF1ResultsJson) :: [Of1Result]
          laps = mapMaybe fastf1Lap (either error id (eitherDecodeStrict fastF1LapsJson))
          drivers = mapMaybe rawDriverOf1 (decodeDrivers driverGrid)
          rows = assembleRows drivers (orderedPositions results) [] laps results
      in map (\r -> (ltPosition r, ltDriver r, ltGap r, ltInterval r, ltLastLap r)) rows
           `shouldBe` [ (1, "VER", "LEADER", "-", "-")
                      , (2, "NOR", "+10.000", "+10.000", "1:23.456")
                      , (3, "LEC", "+25.500", "+15.500", "0:59.500") ]

  describe "Common.RaceControl" $ do
    let start = 1795795200
        end   = start + 3600
        aviso at = RaceControl
          { rcAt = at, rcCategory = "Other", rcMessage = "RISK OF RAIN FOR F1 FREE PRACTICE 2 IS 0%"
          , rcFlag = "", rcScope = "", rcSector = Nothing, rcCar = "", rcLap = Nothing
          , rcStatus = "", rcMode = "" }
        ats = map rcAt
        anyAvisos :: Gen [RaceControl]
        anyAvisos = listOf (aviso <$> choose (start - 4 * 3600, start + 4 * 3600))
        anyEnd :: Gen (Maybe Int)
        anyEnd = do
          closed <- arbitrary
          at <- choose (start - 3600, start + 4 * 3600)
          pure (if closed then Just at else Nothing)

    it "la ventana abre 30 min antes del inicio" $
      raceControlLead `shouldBe` 30 * 60

    it "entra desde 30 min antes del inicio, ese segundo incluido" $
      ats (sessionMessages (Just start) Nothing (map aviso [start - 1801, start - 1800, start]))
        `shouldBe` [start - 1800, start]

    it "con la sesión finalizada, entra hasta ese segundo incluido" $
      ats (sessionMessages (Just start) (Just end) (map aviso [end - 1, end, end + 1]))
        `shouldBe` [end - 1, end]

    it "sin final, la ventana no se cierra" $
      ats (sessionMessages (Just start) Nothing (map aviso [end + 1, start + 30 * 86400]))
        `shouldBe` [end + 1, start + 30 * 86400]

    it "sin hora de inicio, ninguno, haya o no final" $ do
      sessionMessages Nothing Nothing (map aviso [start, end]) `shouldBe` []
      sessionMessages Nothing (Just end) (map aviso [start, end]) `shouldBe` []

    it "los de la sesión anterior y los de después del final, fuera; el orden de llegada, intacto" $
      ats (sessionMessages (Just start) (Just end)
             (map aviso [start - 134 * 60, start + 600, start - 900, end + 480, start + 60]))
        `shouldBe` [start + 600, start - 900, start + 60]

    prop "queda justo lo de la ventana, en el orden en que llegó" $
      forAll ((,) <$> anyAvisos <*> anyEnd) $ \(xs, e) ->
        let kept = sessionMessages (Just start) e xs
        in counterexample (show (ats kept)) $
             kept `isSubsequenceOf` xs
               && all (inSessionWindow start e . rcAt) kept
               && length kept == length (filter (inSessionWindow start e . rcAt) xs)

    prop "cerrar la ventana nunca añade avisos" $
      forAll ((,) <$> anyAvisos <*> choose (start - 3600, start + 4 * 3600)) $ \(xs, e) ->
        sessionMessages (Just start) (Just e) xs `isSubsequenceOf` sessionMessages (Just start) Nothing xs

    it "viaja con sus diez campos y vuelve igual" $ do
      let full = (aviso start)
            { rcCategory = "Flag", rcMessage = "YELLOW IN TRACK SECTOR 7", rcFlag = "YELLOW"
            , rcScope = "Sector", rcSector = Just 7, rcCar = "44", rcLap = Just 12
            , rcStatus = "DEPLOYED", rcMode = "SAFETY CAR" }
      eitherDecode (encode full) `shouldBe` Right full
      fmap (length . KM.keys) (eitherDecode (encode full) :: Either String (KM.KeyMap Value))
        `shouldBe` Right 10

  describe "Common.RaceControl (el widget)" $ do
    let aviso at text = RaceControl
          { rcAt = at, rcCategory = "Other", rcMessage = text
          , rcFlag = "", rcScope = "Track", rcSector = Nothing, rcCar = "", rcLap = Nothing
          , rcStatus = "", rcMode = "" }
        sector at = (aviso at "YELLOW IN TRACK SECTOR 4")
          { rcCategory = "Flag", rcFlag = "YELLOW", rcScope = "Sector", rcSector = Just 4 }
        blue at = (aviso at "WAVED BLUE FLAG FOR CAR 18 (STR) TIMED AT 15:31:07")
          { rcCategory = "Flag", rcFlag = "BLUE", rcScope = "Driver", rcCar = "18" }
        every = Set.fromList messageKinds

    it "messageKind: un tipo por regla" $
      map messageKind
        [ aviso 1 "CAR 44 (HAM) TIME 1:31.204 DELETED - TRACK LIMITS AT TURN 4 LAP 12 15:31:07"
        , blue 1
        , sector 1
        , aviso 1 "FIA STEWARDS: TURN 1 INCIDENT INVOLVING CARS 4 (NOR) AND 16 (LEC) NOTED"
        , aviso 1 "CAR 4 (NOR) - 5 SECOND TIME PENALTY - CAUSING A COLLISION"
        , aviso 1 "SAFETY CAR DEPLOYED"
        , aviso 1 "GREEN LIGHT - PIT EXIT OPEN" ]
        `shouldBe` [KindDeleted, KindBlue, KindSectorFlag, KindStewards, KindStewards, KindRace, KindRace]

    it "messageKind: una vuelta borrada gana a los comisarios, y una azul en un sector es azul" $ do
      messageKind (aviso 1 "FIA STEWARDS: LAP 12 TIME DELETED") `shouldBe` KindDeleted
      messageKind ((blue 1) {rcSector = Just 2}) `shouldBe` KindBlue

    it "messageKind: una vuelta devuelta va a las borradas" $
      messageKind (aviso 1 "CAR 16 (LEC) TIME 1:40.101 WILL BE REINSTATED") `shouldBe` KindDeleted

    it "messageKind: la bandera blanca y negra va a comisarios" $
      messageKind ((aviso 1 "BLACK AND WHITE FLAG FOR CAR 51 (CAM) - TRACK LIMITS")
        { rcCategory = "Flag", rcFlag = "BLACK AND WHITE", rcScope = "Driver", rcCar = "51" })
        `shouldBe` KindStewards

    it "messageKind: la blanca y negra que llega solo como texto va a comisarios" $
      messageKind (aviso 1 "BLACK AND WHITE FLAG FOR CAR 30 (LAW) (15:53:37)") `shouldBe` KindStewards

    it "messageKind: la CLEAR de un sector sigue en banderas de sector" $
      messageKind ((aviso 1 "CLEAR IN TRACK SECTOR 21")
        { rcCategory = "Flag", rcFlag = "CLEAR", rcScope = "Sector", rcSector = Just 21 })
        `shouldBe` KindSectorFlag

    it "messageKind: una bandera sin sector no es de sector" $
      messageKind ((sector 1) {rcSector = Nothing, rcMessage = "CHEQUERED FLAG"}) `shouldBe` KindRace

    it "sin nada guardado, todos menos las banderas de sector" $ do
      kindsFromStored Nothing `shouldBe` defaultKinds
      Set.member KindSectorFlag defaultKinds `shouldBe` False
      Set.size defaultKinds `shouldBe` length messageKinds - 1

    prop "lo guardado vuelve igual, también sin ninguno" $
      forAll (sublistOf messageKinds) $ \ks ->
        kindsFromStored (Just (storedKinds (Set.fromList ks))) === Set.fromList ks

    it "un nombre que no se conoce se ignora" $
      kindsFromStored (Just "azules,lluvia,,sector") `shouldBe` Set.fromList [KindBlue, KindSectorFlag]

    it "kindCounts cuenta los de cada tipo y deja fuera los que no hay" $
      kindCounts [sector 1, sector 2, blue 3] `shouldBe` Map.fromList [(KindSectorFlag, 2), (KindBlue, 1)]

    it "shownMessages: lo más nuevo arriba; a la misma hora, arriba el que llegó después" $
      map rcMessage (shownMessages every Nothing [aviso 10 "A", aviso 20 "B", aviso 10 "C"])
        `shouldBe` ["B", "C", "A"]

    it "shownMessages: solo los tipos elegidos, y hasta el corte incluido" $ do
      map rcAt (shownMessages (Set.fromList [KindBlue]) Nothing [sector 1, blue 2, blue 3]) `shouldBe` [3, 2]
      map rcAt (shownMessages every (Just 2) [blue 1, blue 2, blue 3]) `shouldBe` [2, 1]

    prop "shownMessages: quitar tipos o adelantar el corte nunca añade avisos" $
      forAll (listOf (elements [aviso 5 "SAFETY CAR DEPLOYED", sector 7, blue 9, sector 3])) $ \xs ->
        forAll (sublistOf messageKinds) $ \ks ->
          forAll (choose (0, 12)) $ \c ->
            let n k cut = length (shownMessages k cut xs)
            in n (Set.fromList ks) (Just c) <= n every Nothing

    it "messageDriver: el primero de los destacados que nombra entre paréntesis" $ do
      let incidente = aviso 1 "TURN 1 INCIDENT INVOLVING CARS 4 (NOR) AND 16 (LEC) NOTED"
      messageDriver ["LEC", "NOR"] incidente `shouldBe` Just "LEC"
      messageDriver ["VER"] incidente `shouldBe` Nothing
      messageDriver ["NO"] incidente `shouldBe` Nothing

    it "clockAt: la hora del día con el desfase, a dos dígitos y dando la vuelta a medianoche" $ do
      clockAt 0 (86400 + 3600 + 61) `shouldBe` "01:01:01"
      clockAt (-6 * 3600) (86400 + 3600) `shouldBe` "19:00:00"
      clockAt (4 * 3600) (86400 - 60) `shouldBe` "03:59:00"

    it "circuitClock: sin desfase, «—»" $ do
      circuitClock Nothing 1795795200 `shouldBe` "—"
      circuitClock (Just 14400) 1795795200 `shouldBe` clockAt 14400 1795795200

  describe "Common.Highlight" $ do
    it "toggleShortcut: añade una sigla nueva" $
      toggleShortcut [] "VER" [] `shouldBe` ["VER"]
    it "toggleShortcut: quita la que ya está" $
      toggleShortcut [] "VER" ["VER"] `shouldBe` []
    it "toggleShortcut: la de un grupo no cambia el atajo" $
      toggleShortcut ["LEC"] "LEC" ["VER"] `shouldBe` ["VER"]
    it "shortcutClickable: falso si la destaca un grupo" $ do
      shortcutClickable ["LEC"] "LEC" `shouldBe` False
      shortcutClickable ["LEC"] "VER" `shouldBe` True
    it "withShortcut: grupos y atajo, sin repetir" $
      withShortcut ["LEC"] ["VER", "LEC"] `shouldBe` ["LEC", "VER"]
    it "shortcutFromStored: nada guardado, ninguna" $ do
      shortcutFromStored Nothing `shouldBe` []
      shortcutFromStored (Just "") `shouldBe` []
    it "shortcutFromStored: ignora lo que no son tres letras y los repetidos" $
      shortcutFromStored (Just "VER,xx,NOR,VER,1AB") `shouldBe` ["VER", "NOR"]
    it "storedShortcut: ida y vuelta" $
      shortcutFromStored (Just (storedShortcut ["VER", "NOR"])) `shouldBe` ["VER", "NOR"]

  describe "Common.Weather (el widget)" $ do
    let at t r = Weather {weAt = t, weReading = r}
        track t x = at t qatarReading1 {wrTrackTemp = Just x}
        tracks = map (wrTrackTemp . weReading)
        airs   = map (wrAirTemp . weReading)

    it "compassPoint: 16 puntos, cada uno de ±11,25° alrededor del suyo" $
      map compassPoint [0, 11, 12, 90, 180, 270, 290, 348, 349, 359, 360, 720 + 45, -10]
        `shouldBe` ["N", "N", "NNE", "E", "S", "O", "ONO", "NNO", "N", "N", "N", "NE", "N"]

    it "gaugeText: la cifra de cada dato con su unidad, de la última lectura que lo trae" $ do
      let ws = [at 1 qatarReading1, at 2 qatarReading2]
      map (`gaugeText` ws) gauges
        `shouldBe` ["24.8 °C", "28.2 °C", "69 %", "1018 hPa", "0.5 m/s ONO", "no"]
      gaugeText GaugeAir (ws ++ [at 3 qatarReading2 {wrAirTemp = Nothing}]) `shouldBe` "24.8 °C"
      gaugeText GaugeWind [at 1 qatarReading1 {wrWindDirection = Nothing}] `shouldBe` "0.3 m/s"
      gaugeText GaugeRain [at 1 qatarReading1 {wrRainfall = Just True}] `shouldBe` "sí"

    it "gaugeText: sin lecturas que lo traigan, «—»" $ do
      map (`gaugeText` []) gauges `shouldBe` replicate 6 "—"
      gaugeText GaugeWind [at 1 qatarReading1 {wrWindSpeed = Nothing}] `shouldBe` "—"

    prop "storedGauges y gaugesFromStored: lo guardado vuelve igual" $ \bits ->
      let chosen = Set.fromList [g | (g, True) <- zip gauges bits]
      in gaugesFromStored gauges (Just (storedGauges chosen)) `shouldBe` chosen

    it "gaugesFromStored: sin nada, todos los del menú; lo que el menú no ofrece se ignora" $ do
      gaugesFromStored plottedGauges Nothing `shouldBe` Set.fromList plottedGauges
      gaugesFromStored plottedGauges (Just "lluvia,aire,nube") `shouldBe` Set.fromList [GaugeAir]
      gaugesFromStored gauges (Just "") `shouldBe` Set.empty

    it "la banda recuerda lo suyo aparte de los dos menús del widget" $ do
      let keys = [shownGaugesKey, plottedGaugesKey, bandGaugesKey]
      length (nub keys) `shouldBe` length keys

    it "la gráfica elegida tiene su clave, distinta de las otras tres" $ do
      let keys = [shownGaugesKey, plottedGaugesKey, bandGaugesKey, carouselKey]
      length (nub keys) `shouldBe` length keys

    it "pickedIndex: sin dato, 0" $
      pickedIndex Nothing plots `shouldBe` 0

    it "pickedIndex: el índice del título guardado" $
      pickedIndex (Just "Presión") plots `shouldBe` 2

    it "pickedIndex: un texto que no es título, 0" $
      pickedIndex (Just "Lluvia") plots `shouldBe` 0

    it "pickedIndex: sin gráficas, 0" $
      pickedIndex (Just "Viento") [] `shouldBe` 0

    it "stepIndex: de la última, da la vuelta a la primera" $
      stepIndex 4 3 1 `shouldBe` 0

    it "stepIndex: de la primera, da la vuelta a la última" $
      stepIndex 4 0 (-1) `shouldBe` 3

    it "stepIndex: avanza una" $
      stepIndex 4 1 1 `shouldBe` 2

    it "stepIndex: sin gráficas, 0" $
      stepIndex 0 5 1 `shouldBe` 0

    it "stepIndex: con una sola, 0" $
      stepIndex 1 0 1 `shouldBe` 0

    it "steadyReadings: la pista a 0 °C entre dos de 30 se quita, y las de alrededor no" $
      tracks (steadyReadings [track 1 30, track 2 0, track 3 30.5])
        `shouldBe` [Just 30, Nothing, Just 30.5]

    it "steadyReadings: la primera falsa se queda; la buena que sigue, no; y la siguiente cambia la referencia" $
      tracks (steadyReadings [track 1 0, track 2 24.1, track 3 24.3, track 4 24.5])
        `shouldBe` [Just 0, Nothing, Just 24.3, Just 24.5]

    it "steadyReadings: una falsa entre buenas se quita, y la siguiente se compara con la que se quedó" $
      tracks (steadyReadings [track 1 24.1, track 2 24.3, track 3 0, track 4 24.5])
        `shouldBe` [Just 24.1, Just 24.3, Nothing, Just 24.5]

    it "steadyReadings: dos falsas seguidas y parecidas pasan, y la buena siguiente se pierde" $
      tracks (steadyReadings [track 1 24, track 2 0, track 3 0, track 4 24.5, track 5 24.6])
        `shouldBe` [Just 24, Nothing, Just 0, Nothing, Just 24.6]

    it "steadyReadings: 15 °C justos se quedan; 15,1 no" $ do
      tracks (steadyReadings [track 1 30, track 2 45]) `shouldBe` [Just 30, Just 45]
      tracks (steadyReadings [track 1 30, track 2 45.1]) `shouldBe` [Just 30, Nothing]

    it "steadyReadings: aire y pista, cada uno contra el suyo; lo demás no se toca" $ do
      let ws = [at 1 qatarReading1, at 2 qatarReading1 {wrTrackTemp = Just 0}]
          out = steadyReadings ws
      airs out `shouldBe` [Just 24.8, Just 24.8]
      tracks out `shouldBe` [Just 28.2, Nothing]
      map (wrHumidity . weReading) out `shouldBe` map (wrHumidity . weReading) ws

    it "steadyReadings: una lectura sin cifra no cuenta como la anterior" $
      tracks (steadyReadings [track 1 30, at 2 qatarReading1 {wrTrackTemp = Nothing}, track 3 0])
        `shouldBe` [Just 30, Nothing, Nothing]

    it "shownReadings: hasta el corte incluido, de la más vieja a la más nueva" $ do
      map weAt (shownReadings (Just 20) [track 30 30, track 10 30, track 20 30]) `shouldBe` [10, 20]
      map weAt (shownReadings Nothing [track 30 30, track 10 30]) `shouldBe` [10, 30]

    it "plots: Temperatura (aire y pista), Humedad, Presión y Viento" $
      map plotGauges plots `shouldBe` [[GaugeAir, GaugeTrack], [GaugeHumidity], [GaugePressure], [GaugeWind]]

    it "plotLines: las elegidas de la gráfica que traen alguna cifra" $ do
      let ws = [at 1 qatarReading1 {wrAirTemp = Nothing}]
          temperature = Plot "Temperatura" "°C" [GaugeAir, GaugeTrack]
      plotLines (Set.fromList gauges) ws temperature `shouldBe` [GaugeTrack]
      plotLines (Set.fromList [GaugeAir, GaugeHumidity]) ws temperature `shouldBe` []

    it "gaugeSeries: la hora y la cifra de cada lectura que lo trae" $
      gaugeSeries GaugeTrack [track 1 30, at 2 qatarReading1 {wrTrackTemp = Nothing}, track 3 31]
        `shouldBe` [(1, 30), (3, 31)]

    it "stepPoints: cada cifra, plana hasta la hora de la siguiente" $ do
      stepPoints [] `shouldBe` []
      stepPoints [(1, 5)] `shouldBe` [(1, 5)]
      stepPoints [(1, 5), (4, 7), (6, 2)] `shouldBe` [(1, 5), (4, 5), (4, 7), (6, 7), (6, 2)]

    prop "stepPoints: 2n − 1 puntos, y nunca va en diagonal" $ \xs ->
      let ps = stepPoints (xs :: [(Int, Double)])
      in (length ps == max 0 (2 * length xs - 1))
           && and (zipWith (\(t0, v0) (t1, v1) -> t0 == t1 || v0 == v1) ps (drop 1 ps))

    it "plotRange: sin cifras, nada; menos de 1 de alto, ensanchado alrededor del centro" $ do
      plotRange [] `shouldBe` Nothing
      plotRange [5, 5] `shouldBe` Just (4.5, 5.5)
      plotRange [1, 3, 2] `shouldBe` Just (1, 3)

  -- Lo que puede salir mal en un reloj que pide solo —dos peticiones a la vez, una
  -- tabla que se borra por un fallo puntual— vive aquí y no en 'Widgets.LiveTiming',
  -- que es ciego.
  describe "Common.Shown (refresco)" $ do
    it "arranca sin nada en vuelo, nada que enseñar y ningún fallo" $
      (pollIdle :: Poll Int) `shouldBe` pollOf False Nothing False

    it "arranca pudiendo pedir" $
      canRequest (pollIdle :: Poll Int) `shouldBe` True

    it "con una petición en vuelo, el tic no puede lanzar otra" $
      canRequest (pollStep Sent (pollIdle :: Poll Int)) `shouldBe` False

    it "pedir no toca lo enseñado ni el fallo" $
      pollStep Sent (pollOf False (Just (1 :: Int)) True)
        `shouldBe` (pollOf True (Just 1) True) {pollSent = 1}

    it "cada petición lleva el número siguiente" $
      map nextRequest (scanl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 Nothing, Sent])
        `shouldBe` [1, 2, 2, 3]

    it "el tope de una petición queda por encima de los 30 s del backend" $
      liveRequestTimeoutSeconds `shouldSatisfy` (> 30)

    it "Historical vuelve a pedir a los 30 s de un fallo" $
      historicalRetrySeconds `shouldBe` 30

    it "la respuesta de una petición dada por perdida no cambia nada" $ do
      let lost = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 Nothing]
      pollStep (Arrived 1 (Just 7)) lost `shouldBe` lost

    it "ni pisa a la petición siguiente, que sigue en vuelo" $ do
      let again = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 Nothing, Sent]
      pollStep (Arrived 1 (Just 7)) again `shouldBe` again
      canRequest (pollStep (Arrived 1 (Just 7)) again) `shouldBe` False

    it "la respuesta de la siguiente sí entra y limpia el fallo" $ do
      let again = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 Nothing, Sent]
      pollStep (Arrived 2 (Just 8)) again
        `shouldBe` again {pollInFlight = False, pollShown = Just 8, pollLastFailed = False}

    it "dar por perdida una que ya contestó no cambia nada" $ do
      let done = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 (Just 5)]
      pollStep (Arrived 1 Nothing) done `shouldBe` done

    -- El tic solo envía si 'canRequest'; así, una llegada en el mismo instante que un
    -- envío es siempre una que 'pollStep' ignora, y que el 'leftmost' de
    -- 'Widgets.Live.pollOf' la descarte no pierde nada (punto 121).
    it "si se puede pedir, ninguna llegada cambia el estado" $
      let event = elements ([Sent, Restarted] <> [e n | n <- [0 .. 4], e <- [(`Arrived` Nothing), (`Arrived` Just 7), Missing]])
          series = choose (0, 12) >>= (`vectorOf` event)
       in forAll series $ \es -> forAll event $ \late ->
            let p = foldl (flip pollStep) (pollIdle :: Poll Int) es
             in canRequest p && late `notElem` [Sent, Restarted] ==> pollStep late p === p

    it "una respuesta buena sustituye lo enseñado y libera el reloj" $
      pollStep (Arrived 0 (Just (2 :: Int))) (pollOf True (Just 1) False)
        `shouldBe` pollOf False (Just 2) False

    it "un fallo conserva lo enseñado, lo marca y libera el reloj" $
      pollStep (Arrived 0 Nothing) (pollOf True (Just (1 :: Int)) False)
        `shouldBe` pollOf False (Just 1) True

    it "un fallo sin nada enseñado queda vacío con fallo, que es el «Error al cargar»" $
      pollStep (Arrived 0 Nothing) (pollOf True (Nothing :: Maybe Int) False)
        `shouldBe` pollOf False Nothing True

    it "una respuesta buena tras un fallo limpia el fallo" $
      pollStep (Arrived 0 (Just (3 :: Int))) (pollOf True (Just 1) True)
        `shouldBe` pollOf False (Just 3) False

    it "un 404 es un fallo que dice que lo pedido no existe, y conserva lo enseñado" $
      pollStep (Missing 0) (pollOf True (Just (1 :: Int)) False)
        `shouldBe` (pollOf False (Just 1) True) {pollNotFound = True}

    it "tras un 404, un fallo sin respuesta lo deja; una respuesta buena lo borra" $ do
      let missing = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Missing 1, Sent]
      pollNotFound (pollStep (Arrived 2 Nothing) missing) `shouldBe` True
      pollNotFound (pollStep (Arrived 2 (Just 4)) missing) `shouldBe` False

    it "el 404 de otra petición no cambia nada" $ do
      let asked = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 Nothing, Sent]
      pollStep (Missing 1) asked `shouldBe` asked

    it "cómo acabó la petición, como evento" $
      map (fetchedEvent 3) [Got (5 :: Int), Absent, NotFetched]
        `shouldBe` [Arrived 3 (Just 5), Missing 3, Arrived 3 Nothing]

    it "pedir otra cosa olvida lo enseñado y los fallos, y pide con el número siguiente" $ do
      let shown = (foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Arrived 1 (Just 5), Sent, Missing 2])
      pollStep Restarted shown
        `shouldBe` pollIdle {pollInFlight = True, pollSent = 3}

    it "tras pedir otra cosa, la respuesta de lo anterior no cambia nada" $ do
      let restarted = foldl (flip pollStep) (pollIdle :: Poll Int) [Sent, Restarted]
      pollStep (Arrived 1 (Just 7)) restarted `shouldBe` restarted
      pollStep (Missing 1) restarted `shouldBe` restarted
      pollShown (pollStep (Arrived 2 (Just 8)) restarted) `shouldBe` Just 8

  -- El retraso contra el spoiler: qué se enseña con N segundos de retraso, qué se
  -- guarda, y cómo se lee lo tecleado. Los segundos cuentan desde que se abrió la
  -- página.
  describe "Common.Shown (retraso)" $ do
    let arrivals = [(20, 'c'), (10, 'b'), (0, 'a')] :: Arrivals Char
    it "lee segundos a secas y m:ss" $ do
      map readDelay ["41", "0:41", "0", "45:00", "2700", "1:05"]
        `shouldBe` map Just [41, 41, 0, 2700, 2700, 65]

    it "lo que no tiene la forma, o pasa de 45 min, no vale" $
      map readDelay ["", "abc", "-5", "1:5", "0:75", "45:01", "2701", " 41", "1:2:03", "99999999999999999999"]
        `shouldBe` replicate 10 Nothing

    it "enseña lo más nuevo que tenga al menos N segundos" $ do
      delayedShown 15 30 arrivals `shouldBe` Just 'b'
      delayedShown 10 30 arrivals `shouldBe` Just 'c'
      delayedShown 31 30 arrivals `shouldBe` Nothing

    it "la edad de lo enseñado: lo retrasado, o lo más nuevo si espera o no hay retraso" $ do
      shownAge 15 30 arrivals `shouldBe` Just 20
      shownAge 10 30 arrivals `shouldBe` Just 10
      shownAge 31 30 arrivals `shouldBe` Just 10
      shownAge 0 30 arrivals `shouldBe` Just 10
      shownAge 41 5 ([] :: Arrivals Char) `shouldBe` Nothing

    it "la edad es la de lo que se enseña, retraso a retraso" $
      [shownAge n 30 arrivals >>= \age -> lookup (30 - age) arrivals | n <- [1 .. 40]]
        `shouldBe` [Just (fromMaybe 'c' (delayedShown n 30 arrivals)) | n <- [1 .. 40]]

    it "sin retraso, el refresco tal cual" $
      delayedPoll succ 0 30 arrivals (pollOf False (Just 'c') False)
        `shouldBe` pollOf False (Just 'c') False

    it "con retraso, lo enseñado se retrasa y el fallo se ve al momento" $
      delayedPoll succ 15 30 arrivals (pollOf True (Just 'c') True)
        `shouldBe` pollOf True (Just 'b') True

    it "mientras espera, enseña lo último que llegó pasado por lo que se puede ver" $ do
      delayedPoll succ 41 30 arrivals (pollOf False (Just 'c') False)
        `shouldBe` pollOf False (Just 'd') False
      delayedPoll succ 41 5 [] (pollOf True (Nothing :: Maybe Char) False)
        `shouldBe` pollOf True Nothing False

    it "una llegada es un refresco que volvió bien; el envío y el fallo no lo son" $ do
      landed (pollOf False (Just 'c') False) `shouldBe` Just 'c'
      landed (pollOf True (Just 'c') False) `shouldBe` Nothing
      landed (pollOf False (Just 'c') True) `shouldBe` Nothing
      landed (pollOf False Nothing False :: Poll Char) `shouldBe` Nothing

    it "la dirección da el retraso en segundos o en m:ss, con los dos puntos escapados o no" $
      map delayFromUrl
        [ "http://localhost:3000/?retraso=0:41"
        , "http://localhost:3000/?retraso=38"
        , "http://localhost:3000/?retraso=0%3A41"
        , "http://localhost:3000/?x=1&retraso=45:00#arriba"
        ]
        `shouldBe` map Just [41, 38, 41, 2700]

    it "sin retraso en la dirección, o con uno que no vale, nada" $
      map delayFromUrl
        [ "http://localhost:3000/"
        , "http://localhost:3000/?retraso"
        , "http://localhost:3000/?retraso=1:5"
        , "http://localhost:3000/?otro=41"
        ]
        `shouldBe` replicate 4 Nothing

    it "al abrir, el modo y el número salen de la dirección, lo guardado y el de fábrica" $ do
      let u = "http://localhost:3000/"
      choiceOnOpen (u <> "?retraso=1:30") (Just "2:00") (Just "directo")
        `shouldBe` DelayChoice DelayDeferred 90
      choiceOnOpen (u <> "?retraso=0") (Just "2:00") (Just "diferido")
        `shouldBe` DelayChoice DelayLive 120
      choiceOnOpen (u <> "?retraso=0:00") Nothing Nothing
        `shouldBe` DelayChoice DelayLive 41
      choiceOnOpen u (Just "2:00") (Just "directo")
        `shouldBe` DelayChoice DelayLive 120
      choiceOnOpen u (Just "2:00") Nothing
        `shouldBe` DelayChoice DelayDeferred 120
      choiceOnOpen u (Just "0:00") Nothing
        `shouldBe` DelayChoice DelayLive 41
      choiceOnOpen u (Just "0:00") (Just "diferido")
        `shouldBe` DelayChoice DelayDeferred 41
      choiceOnOpen u (Just "basura") (Just "basura")
        `shouldBe` DelayChoice DelayDeferred delayDefaultSeconds
      choiceOnOpen u Nothing Nothing
        `shouldBe` DelayChoice DelayDeferred delayDefaultSeconds
      choiceOnOpen (u <> "?retraso=1:5") (Just "2:00") (Just "directo")
        `shouldBe` DelayChoice DelayLive 120

    prop "el retraso que se aplica al abrir es el de la dirección, con cualquier lo guardado" $
      forAll (choose (0, delayMaxSeconds)) $ \n s m ->
        choiceDelay (choiceOnOpen ("http://localhost:3000/" <> delayQuery n "")
                                  (T.pack <$> s) (T.pack <$> m)) === n

    it "el modo guardado se vuelve a leer igual" $
      map (modeFromStored . Just . storedMode) [DelayLive, DelayDeferred]
        `shouldBe` [Just DelayLive, Just DelayDeferred]

    it "el retraso se escribe en la dirección como lo enseña el campo, lo demás en su orden" $ do
      delayQuery 120 "?retraso=0&sesion=2026-20-R" `shouldBe` "?sesion=2026-20-R&retraso=2:00"
      delayQuery 41 "" `shouldBe` "?retraso=0:41"
      delayQuery 0 "?retrasos=3" `shouldBe` "?retrasos=3&retraso=0:00"

    prop "lo que se escribe en la dirección se vuelve a leer igual" $
      forAll (choose (0, delayMaxSeconds)) $ \n ->
        delayFromUrl ("http://localhost:3000/" <> delayQuery n "?sesion=2026-20-R") === Just n

    it "la espera cuenta desde lo más viejo que llegó, o desde ahora si no llegó nada" $ do
      delayWait 41 30 arrivals `shouldBe` Just 11
      delayWait 41 5 ([] :: Arrivals Char) `shouldBe` Just 41
      delayWait 15 30 arrivals `shouldBe` Nothing
      delayWait 0 0 ([] :: Arrivals Char) `shouldBe` Nothing

    it "al guardar se poda lo que ningún retraso aceptado puede enseñar" $
      map fst (recordArrival 2800 'e' [(2750, 'd'), (90, 'c'), (80, 'b'), (0, 'a')])
        `shouldBe` [2800, 2750, 90]

    it "los textos de la espera y del tooltip" $ do
      delayWaitLabel 41 32 `shouldBe` "En espera · diferido 0:41 · empieza en 32 s"
      delayNote 41 "feed · En vivo" `shouldBe` "feed · En vivo · diferido 0:41"
      delayNote 0 "feed · En vivo" `shouldBe` "feed · En vivo"
      noticesHeldLabel 23 `shouldBe` "Sin avisos todavía · el primero se ve en 23 s"
      noticesHeldLabel 83 `shouldBe` "Sin avisos todavía · el primero se ve en 1 min 23 s"
      readingsHeldLabel 0 `shouldBe` "Sin lecturas todavía · la primera se ve en 0 s"
      radioHeldLabel 23 `shouldBe` "Sin mensajes de radio todavía · el primero se ve en 23 s"
      radioHeldLabel 83 `shouldBe` "Sin mensajes de radio todavía · el primero se ve en 1 min 23 s"

    it "el retraso por defecto y el tope se leen como se escriben" $
      (readDelay "0:41", readDelay "45:00") `shouldBe` (Just delayDefaultSeconds, Just delayMaxSeconds)

    prop "sin retraso se enseña lo último que llegó" delayZeroShowsNewest

  -- La vuelta y el reloj de la banda, y lo que se calla mientras se espera.
  describe "lapLabel, showsClock, clockLabel y tickClock" $ do
    it "la vuelta" $
      lapLabel (LapProgress 23 57) `shouldBe` "Vuelta 23/57"

    it "ni la carrera ni la Sprint enseñan reloj; libres y clasificación, sí" $ do
      showsClock raceSessionFixture `shouldBe` False
      showsClock ((namedSession "Race" "Sprint" "Chinese Grand Prix") {siLaps = Nothing})
        `shouldBe` False
      showsClock ((namedSession "Qualifying" "Qualifying" "Azerbaijan Grand Prix") {siLaps = Nothing})
        `shouldBe` True
      showsClock ((namedSession "Practice" "Practice 3" "Azerbaijan Grand Prix") {siLaps = Nothing})
        `shouldBe` True

    it "una sesión que publica vueltas no enseña reloj, se llame como se llame" $
      showsClock (namedSession "Sprint" "Sprint" "Chinese Grand Prix") `shouldBe` False

    it "el reloj, compacto y con horas solo a partir de una" $ do
      clockLabel (SessionClock 754 True) `shouldBe` "Quedan 12:34"
      clockLabel (SessionClock 3600 True) `shouldBe` "Quedan 1:00:00"

    it "el reloj baja solo si corre, y no baja de cero" $ do
      tickClock (SessionClock 60 True) `shouldBe` SessionClock 59 True
      tickClock (SessionClock 60 False) `shouldBe` SessionClock 60 False
      tickClock (SessionClock 0 True) `shouldBe` SessionClock 0 True

    it "mientras espera, la sesión se nombra pero no dice estado, vuelta, reloj ni parte" $
      waitingSession raceSessionFixture {siPart = Just 2}
        `shouldBe` raceSessionFixture {siState = Nothing, siLaps = Nothing, siClock = Nothing}

    it "la banda calla el reloj donde showsClock lo calla" $ do
      shownClock raceSessionFixture `shouldBe` Nothing
      shownClock ((namedSession "Qualifying" "Qualifying" "Azerbaijan Grand Prix") {siLaps = Nothing})
        `shouldBe` Just (SessionClock 5400 True)

    it "mientras la sesión rueda, la derecha dice la vuelta o, sin ella, el reloj" $ do
      bandRight 0 NextSilent (Just (LapProgress 23 57)) Nothing `shouldBe` "Vuelta 23/57"
      bandRight 0 NextSilent Nothing (Just (SessionClock 754 True)) `shouldBe` "Quedan 12:34"
      bandRight 0 NextSilent Nothing Nothing `shouldBe` ""

    it "si no rueda, la derecha dice la próxima sesión aunque haya vuelta" $
      bandRight 0 (NextStartsIn (12 * 60)) (Just (LapProgress 57 57)) Nothing
        `shouldBe` "empieza en 12 min"

    it "mientras espera, la tabla no tiene filas pero sí dice qué viene después" $
      waitingTable 0 liveTableFixture {liveNext = NextStartsIn 60}
        `shouldBe` LiveTable (Just (waitingSession raceSessionFixture)) [] [] (NextStartsIn 60) Nothing

    it "mientras espera, tampoco enseña stints: la parada no sale antes que en la TV" $
      liveStints (waitingTable 0 liveTableFixture {liveStints = [borStint]}) `shouldBe` []

    it "con la sesión acabada hace menos del diferido, la derecha queda vacía" $
      liveNext (waitingTable 60 liveTableFixture {liveNext = NextStartsIn 60, liveEndedAgo = Just 10})
        `shouldBe` NextSilent

    it "con la sesión acabada hace tanto como el diferido, dice lo que viene" $
      liveNext (waitingTable 60 liveTableFixture {liveNext = NextStartsIn 60, liveEndedAgo = Just 60})
        `shouldBe` NextStartsIn 60

    it "sin saber cuándo acabó, dice lo que viene" $
      liveNext (waitingTable 60 liveTableFixture {liveNext = NextStartsIn 60, liveEndedAgo = Nothing})
        `shouldBe` NextStartsIn 60

    it "sin diferido, dice lo que viene aunque acabe de acabar" $
      liveNext (waitingTable 0 liveTableFixture {liveNext = NextStartsIn 60, liveEndedAgo = Just 0})
        `shouldBe` NextStartsIn 60

  -- Una respuesta 200 que no nombra su sesión no es un fallo, así que 'pollStep' no
  -- la conserva: la tabla llega entera y lo que falta es un campo de dentro. Lo que
  -- aquí se prueba es qué queda en pantalla cuando eso pasa, y que se pueda cablear
  -- a un refresco que cambia dos veces por ciclo sin filtrar antes.
  describe "Common.Shown (lo conservado)" $ do
    it "antes de la primera llegada buena no hay nada que enseñar ni que marcar" $
      (keptNothing :: Kept Int) `shouldBe` Kept Nothing False

    it "una llegada con dato sustituye y deja de marcar" $
      keepLast (Just (2 :: Int)) (Kept (Just 1) True) `shouldBe` Kept (Just 2) False

    it "una llegada sin dato conserva lo anterior y lo marca" $
      keepLast Nothing (Kept (Just (1 :: Int)) False) `shouldBe` Kept (Just 1) True

    it "una llegada sin dato sobre un vacío no marca el vacío" $
      keepLast Nothing (keptNothing :: Kept Int) `shouldBe` Kept Nothing False

    it "dos llegadas vacías seguidas conservan la última buena, no la penúltima" $
      let good = keepLast (Just (7 :: Int)) (Kept (Just 1) False)
       in keepLast Nothing (keepLast Nothing good) `shouldBe` Kept (Just 7) True

    it "repetir la misma llegada con dato no cambia lo conservado" $
      let once = keepLast (Just (5 :: Int)) keptNothing
       in keepLast (Just 5) once `shouldBe` once

    it "repetir una llegada sin dato no cambia lo conservado" $
      let once = keepLast Nothing (Kept (Just (5 :: Int)) False)
       in keepLast Nothing once `shouldBe` once

    -- El título y el estado de la banda salen del MISMO campo, así que conservar la
    -- sesión entera cuesta lo mismo que conservar solo el nombre y arregla las dos
    -- mitades a la vez. Este caso es lo que lo afirma.
    it "lo conservado arrastra el estado que va dentro de la sesión" $
      let shown = keepLast (Just (stateOf SessionFinalised)) keptNothing
          gap   = keepLast Nothing shown
       in (siState =<< keptValue gap, keptStale gap)
            `shouldBe` (Just (StateReading SessionFinalised Heard), True)

  describe "sourcedFrom" $ do
    it "lee la procedencia y el instante de sus cabeceras, recortando" $
      sourcedFrom
        (`lookup` [("X-Data-Origin", "cached"), ("X-Data-Fetched-At", " 2026-09-11T14:03:22Z ")])
        ()
        `shouldBe` Sourced (Just Cached) Nothing (Just "2026-09-11T14:03:22Z") ()

    it "lee también la fuente, que es la tercera cabecera" $
      sourcedFrom
        (`lookup` [("X-Data-Origin", "fresh"), ("X-Data-Source", " FEED ")])
        ()
        `shouldBe` Sourced (Just Fresh) (Just Feed) Nothing ()

    it "sin cabeceras no adivina: procedencia, fuente e instante en Nothing" $
      sourcedFrom (`lookup` []) () `shouldBe` Sourced Nothing Nothing Nothing ()

    it "una procedencia irreconocible es Nothing, y el valor llega igual" $
      sourcedFrom (`lookup` [("X-Data-Origin", "live")]) 'x'
        `shouldBe` Sourced Nothing Nothing Nothing 'x'

    -- El dato de ejemplo no sale de ninguna fuente, así que su respuesta no lleva
    -- la cabecera: ausente y desconocida se leen igual, y es lo correcto.
    it "un dato con procedencia pero sin fuente es un caso normal, no un fallo" $
      sourcedFrom (`lookup` [("X-Data-Origin", "sample")]) ()
        `shouldBe` Sourced (Just Sample) Nothing Nothing ()

    -- Pedir y leer son dos sitios: un cliente XHR solo recibe las cabeceras que
    -- declaró, y una que se lea sin pedirse llega SIEMPRE ausente — que aquí
    -- significa duda y no error, así que nadie se entera. `sourcedHeaders` existe
    -- para que sea una sola lista, y este caso es lo que lo comprueba: alimenta a
    -- `sourcedFrom` con lo que esa lista nombra y NADA más, de modo que un campo
    -- cuya cabecera quedara fuera sale `Nothing` y esto se pone rojo.
    --
    -- Es la red que el paquete `frontend` no puede tener, porque no tiene suite.
    it "pidiendo solo sourcedHeaders, sourcedFrom puebla sus tres campos" $
      let served = [ (originHeader,    "cached")
                   , (sourceHeader,    "feed")
                   , (fetchedAtHeader, "2026-09-11T14:03:22Z")
                   ]
          onlyRequested n =
            if n `elem` sourcedHeaders then lookup n served else Nothing
       in sourcedFrom onlyRequested ()
            `shouldBe` Sourced (Just Cached) (Just Feed) (Just "2026-09-11T14:03:22Z") ()

  -- El indicador cruza las dos preguntas que 'Common.Origin' y el refresco
  -- responden por separado —de dónde salió lo que se ve, y si lo último que se
  -- pidió volvió—, y es el único sitio donde se cruzan. Lo que aquí se prueba es
  -- el reparto: el color dice la procedencia y el parpadeo dice «ahora mismo»,
  -- así que un fallo NO puede cambiar el color, y «en vivo» SÍ tiene que dejar
  -- de decirse.
  describe "Common.Shown (indicador)" $ do
    it "recoge la procedencia, la fuente, el instante y el fallo de lo que se está enseñando" $
      indicatorFrom True True
        (pollOf False (Just (Sourced (Just Cached) (Just OpenF1) (Just fetchedAtIso) [1 :: Int])) True)
        `shouldBe` Indicator True (Just Cached) (Just OpenF1) (Just fetchedAtIso) True True True False

    it "antes de la primera respuesta no hay nada que enseñar ni procedencia" $
      indicatorFrom False False (pollIdle :: Poll (Sourced [Int]))
        `shouldBe` Indicator False Nothing Nothing Nothing False False False False

    it "la sesión rodando entra por argumento y no sale del refresco" $
      -- El mismo `Poll` con las dos respuestas: nada de lo que el refresco trae lo
      -- decide, que es lo que permite que `Common.Shown` no conozca el dominio.
      map (\r -> indicatorFrom r False (pollIdle :: Poll (Sourced [Int]))) [True, False]
        `shouldBe` [ Indicator False Nothing Nothing Nothing False True False False
                   , Indicator False Nothing Nothing Nothing False False False False
                   ]

    it "con la sesión rodando, los seis estados del punto con su modificador" $
      map indicatorClass
        [ shownAs (Just Fresh)  Nothing             False
        , shownAs (Just Fresh)  Nothing             True
        , shownAs (Just Recent) (Just fetchedAtIso) False
        , shownAs (Just Cached) (Just fetchedAtIso) False
        , shownAs (Just Sample) Nothing             False
        , shownAs Nothing       Nothing             False
        ]
        `shouldBe` [ "widget__badge widget__badge--live"
                   , "widget__badge widget__badge--stalled"
                   , "widget__badge widget__badge--recent"
                   , "widget__badge widget__badge--saved"
                   , "widget__badge widget__badge--sample"
                   , "widget__badge widget__badge--unknown"
                   ]

    -- El séptimo modificador, y el motivo de que sea uno y no dos: fuera de sesión
    -- el backend se frena, así que la respuesta llega `fresh` y `recent` un ciclo sí
    -- y otro no. Si cada sello conservara su punto, el punto latiría cada diez
    -- segundos, que es el movimiento que este modificador existe para quitar.
    it "sin sesión, los dos sellos de refresco bueno caen en el mismo punto apagado" $
      map (indicatorClass . offAir)
        [ shownAs (Just Fresh)  Nothing             False
        , shownAs (Just Recent) (Just fetchedAtIso) False
        ]
        `shouldBe` [ "widget__badge widget__badge--idle"
                   , "widget__badge widget__badge--idle"
                   ]

    -- La otra mitad de la decisión, y la que impide que apagar tape un fallo: sin
    -- sesión, lo que salió mal se sigue pintando como lo que salió mal.
    it "sin sesión, los puntos que avisan de un fallo no se apagan" $
      map (indicatorClass . offAir)
        [ shownAs (Just Fresh)  Nothing             True
        , shownAs (Just Recent) (Just fetchedAtIso) True
        , shownAs (Just Cached) (Just fetchedAtIso) False
        , shownAs (Just Sample) Nothing             False
        , shownAs Nothing       Nothing             False
        ]
        `shouldBe` [ "widget__badge widget__badge--stalled"
                   , "widget__badge widget__badge--stalled"
                   , "widget__badge widget__badge--saved"
                   , "widget__badge widget__badge--sample"
                   , "widget__badge widget__badge--unknown"
                   ]

    -- Seis modificadores para cuatro procedencias, porque no hay biyección: un dato
    -- reciente cuyo refresco no volvió se lee igual que uno fresco en la misma
    -- situación, así que los dos caen en `--stalled`. Es lo que impide que el punto
    -- siga afirmando que la página se está actualizando cuando ya no lo hace.
    it "un refresco fallido lleva al mismo punto venga de fresco o de reciente" $
      map indicatorClass
        [ shownAs (Just Fresh)  Nothing             True
        , shownAs (Just Recent) (Just fetchedAtIso) True
        ]
        `shouldBe` [ "widget__badge widget__badge--stalled"
                   , "widget__badge widget__badge--stalled"
                   ]

    -- La mitad del reparto que no se ve mirando: la clase `--live` es de UN estado
    -- de todos los que `everyIndicator` enumera. Escrito así, un estado nuevo que se
    -- colara en ella rompe el caso sin que nadie tenga que acordarse. Y es la única
    -- que se mueve: el parpadeo afirma que hay sesión rodando y que el refresco está
    -- volviendo, o sea las dos cosas a la vez.
    it "solo el dato fresco, con el refresco volviendo y la sesión rodando, lleva la clase del directo" $
      filter ((== "widget__badge widget__badge--live") . indicatorClass) everyIndicator
        `shouldBe` [shownAs (Just Fresh) Nothing False]

    -- El mismo barrido para el apagado, que es lo que impide que se lo coma un
    -- estado más: son exactamente dos y los dos son sin sesión.
    it "solo los dos sellos de refresco bueno sin sesión llevan la clase del apagado" $
      filter ((== "widget__badge widget__badge--idle") . indicatorClass) everyIndicator
        `shouldBe` [ offAir (shownAs (Just Fresh)  Nothing             False)
                   , offAir (shownAs (Just Recent) (Just fetchedAtIso) False)
                   ]

    it "un refresco fallido no cambia el punto del dato guardado ni el del de ejemplo" $
      map indicatorClass
        [ shownAs (Just Cached) (Just fetchedAtIso) True
        , shownAs (Just Sample) Nothing             True
        ]
        `shouldBe` [ "widget__badge widget__badge--saved"
                   , "widget__badge widget__badge--sample"
                   ]

    it "el dato fresco dice que está en vivo, y con el periodo real del refresco" $
      indicatorTooltip (shownAs (Just Fresh) Nothing False)
        `shouldBe` ("En vivo: se actualiza cada " <> T.pack (show liveRefreshSeconds) <> " s")

    -- No se compone: «en vivo» dejó de ser cierto en cuanto el refresco falló,
    -- así que decirlo además del fallo sería decir las dos cosas a la vez.
    it "el dato fresco que no se pudo recargar sustituye su aviso, no lo acumula" $
      indicatorTooltip (shownAs (Just Fresh) Nothing True)
        `shouldBe` "No se pudo recargar: se muestra la tabla anterior"

    -- Fuera de sesión «en vivo» es falso y el periodo no: la página pregunta igual,
    -- y quien se frena por detrás es el backend. Por eso lo que cambia es la cabeza
    -- de la frase y no el número, que sigue saliendo de `liveRefreshSeconds`.
    it "sin sesión, el dato fresco dice que no hay sesión y conserva el periodo" $
      indicatorTooltip (offAir (shownAs (Just Fresh) Nothing False))
        `shouldBe` ("Sin sesión en marcha: se actualiza cada "
                      <> T.pack (show liveRefreshSeconds) <> " s")

    -- El punto es el mismo que el del fresco sin sesión y el aviso NO: el punto se
    -- ve sin querer y tiene que estar quieto; el aviso solo sale al apuntarlo, y ahí
    -- decir de cuándo es el dato vale más que repetir que no hay carrera.
    it "sin sesión, el reciente comparte punto con el fresco pero conserva su aviso" $
      ( indicatorClass (offAir (shownAs (Just Recent) (Just fetchedAtIso) False))
      , indicatorTooltip (offAir (shownAs (Just Recent) (Just fetchedAtIso) False))
      )
        `shouldBe` ( "widget__badge widget__badge--idle"
                   , "Dato reciente: no se ha vuelto a preguntar (14:03 UTC)"
                   )

    it "una sesión elegida ya corrida, fresca o reciente: que no cambia, con su hora" $
      map (\o -> indicatorTooltip ((offAir (shownFrom OpenF1 (Just o) (Just fetchedAtIso) False)) {indPast = True}))
          [Fresh, Recent]
        `shouldBe` replicate 2 "OpenF1 · Sesión terminada: no cambia (14:03 UTC)"

    it "una sesión elegida ya corrida que falla, o guardada porque no responde: el aviso de siempre" $ do
      let past i = i {indPast = True}
      indicatorTooltip (past (offAir (shownAs (Just Fresh) Nothing True)))
        `shouldBe` indicatorTooltip (offAir (shownAs (Just Fresh) Nothing True))
      indicatorTooltip (past (offAir (shownAs (Just Cached) (Just fetchedAtIso) False)))
        `shouldBe` indicatorTooltip (offAir (shownAs (Just Cached) (Just fetchedAtIso) False))

    it "el dato guardado lleva la hora ya legible, y no el instante tal cual viaja" $
      indicatorTooltip (shownAs (Just Cached) (Just fetchedAtIso) False)
        `shouldBe` "Dato guardado: la fuente no responde ahora mismo (14:03 UTC)"

    it "el reciente lleva su hora y NO acusa a la fuente de no responder" $
      -- El motivo entero de que el cuarto sello exista: cuando el backend se frena a
      -- sí mismo, el aviso del guardado sería falso la mayor parte del tiempo.
      indicatorTooltip (shownAs (Just Recent) (Just fetchedAtIso) False)
        `shouldBe` "Dato reciente: no se ha vuelto a preguntar (14:03 UTC)"

    it "reciente y fallo también son dos hechos, y se componen igual" $
      -- Compone por el mismo camino que el guardado: `indicatorTooltip` no nombra a
      -- ninguno de los dos, los deja caer en su rama común.
      indicatorTooltip (shownAs (Just Recent) (Just fetchedAtIso) True)
        `shouldBe` "Dato reciente: no se ha vuelto a preguntar (14:03 UTC). \
                   \No se pudo recargar: se muestra la tabla anterior"

    it "guardado y fallo son dos hechos, y el tooltip los dice los dos" $
      indicatorTooltip (shownAs (Just Cached) (Just fetchedAtIso) True)
        `shouldBe` "Dato guardado: la fuente no responde ahora mismo (14:03 UTC). \
                   \No se pudo recargar: se muestra la tabla anterior"

    -- La otra punta del 59: el feed ya dio la sesión por finalizada y lo guardado es
    -- su última tabla. El feed sí responde; quien todavía no publica es OpenF1.
    it "lo guardado del feed con la sesión finalizada lo dice, y no acusa a la fuente" $
      indicatorTooltip (finalisedFeed False)
        `shouldBe` "Feed oficial · Sesión finalizada: la última tabla del feed (14:03 UTC). \
                   \OpenF1 todavía no publica"

    it "finalizada pero de OpenF1, o del feed sin finalizar, sigue con el aviso de siempre" $
      -- Se siembra también el caso que sí cambia, para que la aserción no pase con la
      -- rama nueva sin escribir.
      map indicatorTooltip
          [ (shownFrom OpenF1 (Just Cached) (Just fetchedAtIso) False) {indFinalised = True}
          , shownFrom Feed (Just Cached) (Just fetchedAtIso) False
          , finalisedFeed False
          ]
        `shouldBe`
          [ "OpenF1 · Dato guardado: la fuente no responde ahora mismo (14:03 UTC)"
          , "Feed oficial · Dato guardado: la fuente no responde ahora mismo (14:03 UTC)"
          , "Feed oficial · Sesión finalizada: la última tabla del feed (14:03 UTC). \
            \OpenF1 todavía no publica"
          ]

    it "con el refresco caído son dos hechos, y se componen como los demás" $
      indicatorTooltip (finalisedFeed True)
        `shouldBe` "Feed oficial · Sesión finalizada: la última tabla del feed (14:03 UTC). \
                   \OpenF1 todavía no publica. No se pudo recargar: se muestra la tabla anterior"

    it "el punto no cambia: sigue siendo el de lo guardado" $
      map (indicatorClass . finalisedFeed) [False, True]
        `shouldBe` replicate 2 "widget__badge widget__badge--saved"

    it "el dato de ejemplo avisa de que lo es, falle o no el refresco" $
      map (indicatorTooltip . shownAs (Just Sample) Nothing) [False, True]
        `shouldBe` [ "Datos de ejemplo: la fuente nunca ha respondido"
                   , "Datos de ejemplo: la fuente nunca ha respondido. \
                     \No se pudo recargar: se muestra la tabla anterior"
                   ]

    it "sin procedencia reconocible lo dice, y compone igual con el fallo" $
      map (indicatorTooltip . shownAs Nothing Nothing) [False, True]
        `shouldBe` [ "Procedencia desconocida"
                   , "Procedencia desconocida. No se pudo recargar: se muestra la tabla anterior"
                   ]

    -- El caso del fallo en la PRIMERA carga, que es el que obliga a que el
    -- indicador sepa si hay tabla: el cuerpo de la tarjeta ya pinta su «Error al
    -- cargar», y prometer «se muestra la tabla anterior» sin tabla es mentir.
    it "sin nada en pantalla, el fallo no promete una tabla anterior" $
      indicatorTooltip ((shownAs Nothing Nothing True) {indShown = False})
        `shouldBe` "Procedencia desconocida"

    it "un instante ilegible deja el tooltip sin hora, pero sigue avisando" $
      indicatorTooltip (shownAs (Just Cached) (Just "ayer por la tarde") False)
        `shouldBe` "Dato guardado: la fuente no responde ahora mismo"

    -- La fuente es el segundo eje y el punto ya pinta el primero: si el color
    -- cambiara con ella, dos señales distintas compartirían pintura.
    it "la fuente no cambia el punto: el color sigue siendo el del peldaño" $
      map indicatorClass
        [ shownFrom Feed   (Just Fresh)  Nothing             False
        , shownFrom OpenF1 (Just Fresh)  Nothing             False
        , shownFrom OpenF1 (Just Cached) (Just fetchedAtIso) False
        ]
        `shouldBe` [ "widget__badge widget__badge--live"
                   , "widget__badge widget__badge--live"
                   , "widget__badge widget__badge--saved"
                   ]

    it "la fuente va delante y con su nombre legible, no con el valor de la cabecera" $
      map (\s -> indicatorTooltip (shownFrom s (Just Fresh) Nothing False)) [Feed, OpenF1]
        `shouldBe` [ "Feed oficial · En vivo: se actualiza cada "
                       <> T.pack (show liveRefreshSeconds) <> " s"
                   , "OpenF1 · En vivo: se actualiza cada "
                       <> T.pack (show liveRefreshSeconds) <> " s"
                   ]

    -- El caso largo, que es el que la fuente podía empeorar: dos frases compuestas
    -- más la etiqueta. Por eso la fuente va delante y separada por «·».
    it "guardado, fallo y fuente caben los tres, y la fuente no encadena otra frase" $
      indicatorTooltip (shownFrom OpenF1 (Just Cached) (Just fetchedAtIso) True)
        `shouldBe` "OpenF1 · Dato guardado: la fuente no responde ahora mismo (14:03 UTC). \
                   \No se pudo recargar: se muestra la tabla anterior"

    it "el dato fresco que no se pudo recargar conserva su fuente" $
      indicatorTooltip (shownFrom Feed (Just Fresh) Nothing True)
        `shouldBe` "Feed oficial · No se pudo recargar: se muestra la tabla anterior"

    -- El respaldo estático nunca salió de una fuente, así que su respuesta no trae
    -- la cabecera y su tooltip no gana etiqueta: es la razón de que el campo sea
    -- 'Maybe' y no un tercer valor de 'Source'.
    it "el dato de ejemplo no lleva fuente, porque no la tuvo" $
      indicatorTooltip (shownAs (Just Sample) Nothing False)
        `shouldBe` "Datos de ejemplo: la fuente nunca ha respondido"

    it "una fuente conocida con la procedencia desconocida sigue diciéndose" $
      indicatorTooltip (shownFrom Feed Nothing Nothing False)
        `shouldBe` "Feed oficial · Procedencia desconocida"

  describe "fetchedAtLabel" $ do
    it "saca la hora y el minuto del instante que emite el backend" $
      fetchedAtLabel fetchedAtIso `shouldBe` Just "14:03 UTC"

    it "la fracción de segundo no le estorba, y los espacios tampoco" $
      map fetchedAtLabel ["2026-09-11T14:03:22.512Z", "  2026-09-11T14:03:22Z  "]
        `shouldBe` [Just "14:03 UTC", Just "14:03 UTC"]

    -- La medianoche es el caso que un recorte mal hecho convierte en `Nothing`
    -- una vez al día y solo una vez al día.
    it "la medianoche es una hora como las demás" $
      fetchedAtLabel "2026-09-11T00:00:00Z" `shouldBe` Just "00:00 UTC"

    it "lo que no tiene esa forma no se adivina" $
      map fetchedAtLabel ["", "   ", "2026-09-11", "ayer", "2026-09-11T4:03:22Z"]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Nothing]

  -- El automatismo del GP: las reglas, con las horas del viernes de Austin.
  describe "Auto.resolveDay" $ do
    it "sin nada es hoy, y el día de la semana es el próximo, HOY INCLUIDO" $
      -- El viernes 23 se lanza el mismo viernes: «viernes» no puede saltar al 30.
      map (Auto.resolveDay austinFriday) [Nothing, Just "viernes", Just "sabado", Just "jueves"]
        `shouldBe` [ Right ("viernes", austinFriday)
                   , Right ("viernes", austinFriday)
                   , Right ("sabado", fromGregorian 2026 10 24)
                   , Right ("jueves", fromGregorian 2026 10 29)
                   ]

    it "acepta acentos, mayúsculas y espacios, y nombra la carpeta sin acentos" $
      map (Auto.resolveDay austinFriday) [Just " SÁBADO ", Just "Miércoles"]
        `shouldBe` [ Right ("sabado", fromGregorian 2026 10 24)
                   , Right ("miercoles", fromGregorian 2026 10 28)
                   ]

    it "lo que no es un día no se adivina" $
      map (isLeft . Auto.resolveDay austinFriday . Just) ["vier", "", "friday"]
        `shouldBe` [True, True, True]

  describe "Auto.slotsOn" $
    it "cuenta el día en hora de México, no en UTC, y ordena por hora" $
      -- Las 02:00 UTC del sábado son las 20:00 del viernes en México.
      Auto.slotsOn austinFriday
          [ Auto.Slot "Practice 3" (atUtc 24 17 30)
          , Auto.Slot "Tarde"      (atUtc 24 2 0)
          , Auto.Slot "Practice 1" (atUtc 23 17 30)
          ]
        `shouldBe` [Auto.Slot "Practice 1" (atUtc 23 17 30), Auto.Slot "Tarde" (atUtc 24 2 0)]

  describe "Auto.dayPlan" $ do
    it "el viernes lanzado a las 10:00: vigía, observador y comprobaciones ya, cada grabación a T−45, sin y con cuenta" $
      Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots
        `shouldBe` [ Auto.Planned (Auto.Checks Nothing)             (atUtc 23 16 0)  Nothing
                   , Auto.Planned Auto.Vigia                        (atUtc 23 16 0)  (Just (atUtc 24 3 0))
                   , Auto.Planned (Auto.Observer (Just (atUtc 23 18 0))) (atUtc 23 16 0) (Just (atUtc 24 3 0))
                   , Auto.Planned Auto.Memory                       (atUtc 23 16 0)  (Just (atUtc 24 3 0))
                   , Auto.Planned Auto.ManualVigia                  (atUtc 23 16 0)  (Just (atUtc 24 3 0))
                   , Auto.Planned (Auto.Recording Auto.WithoutAccount "Practice 1")     (atUtc 23 16 45) (Just (atUtc 23 23 30))
                   , Auto.Planned (Auto.Recording Auto.WithAccount "Practice 1")        (atUtc 23 16 45) (Just (atUtc 23 23 30))
                   , Auto.Planned (Auto.Checks (Just "Practice 1")) (atUtc 23 16 45) Nothing
                   , Auto.Planned (Auto.Recording Auto.WithoutAccount "Practice 2")     (atUtc 23 20 15) (Just (atUtc 24 3 0))
                   , Auto.Planned (Auto.Recording Auto.WithAccount "Practice 2")        (atUtc 23 20 15) (Just (atUtc 24 3 0))
                   , Auto.Planned (Auto.Checks (Just "Practice 2")) (atUtc 23 20 15) Nothing
                   ]

    it "lanzado tarde, lo que debía haber arrancado arranca ya y su tanda sobra" $
      take 6 (Auto.dayPlan Auto.capAfterStart (atUtc 23 17 0) austinSlots)
        `shouldBe` [ Auto.Planned (Auto.Checks Nothing)         (atUtc 23 17 0) Nothing
                   , Auto.Planned Auto.Vigia                    (atUtc 23 17 0) (Just (atUtc 24 3 0))
                   , Auto.Planned (Auto.Observer (Just (atUtc 23 18 0))) (atUtc 23 17 0) (Just (atUtc 24 3 0))
                   , Auto.Planned Auto.Memory                   (atUtc 23 17 0) (Just (atUtc 24 3 0))
                   , Auto.Planned Auto.ManualVigia              (atUtc 23 17 0) (Just (atUtc 24 3 0))
                   , Auto.Planned (Auto.Recording Auto.WithoutAccount "Practice 1") (atUtc 23 17 0) (Just (atUtc 23 23 30))
                   ]

    it "una sesión con el tope pasado no se programa, y sin sesiones no hay nada" $
      ( map Auto.plPiece (Auto.dayPlan Auto.capAfterStart (atUtc 23 23 40) austinSlots)
      , Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) []
      )
        `shouldBe` ( [ Auto.Checks Nothing, Auto.Vigia, Auto.Observer (Just (atUtc 23 18 0)), Auto.Memory, Auto.ManualVigia
                     , Auto.Recording Auto.WithoutAccount "Practice 2", Auto.Recording Auto.WithAccount "Practice 2" ]
                   , [] )

    it "el tope es el que se le da: el ensayo lo acorta; sin P1 el observador no tiene pausa" $
      Auto.dayPlan (15 * 60) (atUtc 23 16 0) [Auto.Slot "Ensayo" (atUtc 23 16 10)]
        `shouldBe` [ Auto.Planned (Auto.Checks Nothing)    (atUtc 23 16 0) Nothing
                   , Auto.Planned Auto.Vigia               (atUtc 23 16 0) (Just (atUtc 23 16 25))
                   , Auto.Planned (Auto.Observer Nothing)  (atUtc 23 16 0) (Just (atUtc 23 16 25))
                   , Auto.Planned Auto.Memory              (atUtc 23 16 0) (Just (atUtc 23 16 25))
                   , Auto.Planned Auto.ManualVigia         (atUtc 23 16 0) (Just (atUtc 23 16 25))
                   , Auto.Planned (Auto.Recording Auto.WithoutAccount "Ensayo") (atUtc 23 16 0) (Just (atUtc 23 16 25))
                   , Auto.Planned (Auto.Recording Auto.WithAccount "Ensayo")    (atUtc 23 16 0) (Just (atUtc 23 16 25))
                   ]

    it "la pausa del observador es la foto del reloj: de +30 a +45 min de la P1 prevista" $
      ( Auto.clockPhotoWindow austinSlots
      , Auto.clockPhotoWindow [practice2Slot]
      , map (\t -> Auto.inPause t (Auto.clockPhotoWindow austinSlots))
          [atUtc 23 17 59, atUtc 23 18 0, atUtc 23 18 14, atUtc 23 18 15]
      )
        `shouldBe` ( Just (atUtc 23 18 0, atUtc 23 18 15)
                   , Nothing
                   , [False, True, True, False]
                   )

  -- El GP de una vez, con Brasil y Las Vegas 2026: lo que no es del GP que viene también está.
  describe "Auto.gpAhead y Auto.gpPlan" $ do
    it "el GP que viene es el primero con algo por delante; sin nada, ninguno" $
      ( Auto.gpAhead Auto.capAfterStart (novUtc 5 0 0) gpSeason
      , Auto.gpAhead Auto.capAfterStart (novUtc 9 0 0) gpSeason
      , Auto.gpAhead Auto.capAfterStart (novUtc 30 0 0) gpSeason
      , Auto.gpAhead Auto.capAfterStart (novUtc 5 0 0) []
      )
        `shouldBe` (brazilSlots, vegasSlots, [], [])

    it "dos sesiones a 3 días son del mismo GP; a un minuto más, de dos" $
      let at3 = [Auto.Slot "Race" (novUtc 4 12 0), Auto.Slot "Practice 1" (novUtc 1 12 0)]
          past3 = [Auto.Slot "Race" (novUtc 4 12 1), Auto.Slot "Practice 1" (novUtc 1 12 0)]
       in map (map Auto.slotName . Auto.gpAhead Auto.capAfterStart (novUtc 1 0 0)) [at3, past3]
            `shouldBe` [["Practice 1", "Race"], ["Practice 1"]]

    it "Las Vegas lanzado el lunes 16: jueves, viernes y sábado de México, cada uno a T−90 de su primera sesión" $
      gpDays (Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason)
        `shouldBe` [ ("jueves", fromGregorian 2026 11 19, Just (novUtc 19 23 0), ["Practice 1", "Practice 2"])
                   , ("viernes", fromGregorian 2026 11 20, Just (novUtc 20 23 0), ["Practice 3", "Qualifying"])
                   , ("sabado", fromGregorian 2026 11 21, Just (novUtc 22 2 30), ["Race"])
                   ]

    it "el jueves de Las Vegas entero: lo del día a T−90, cada grabación a T−45, la pausa solo con P1" $
      ( map Auto.gdPlan (take 1 (Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason))
      , map (map Auto.plPiece . Auto.gdPlan) (drop 1 (Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason))
      )
        `shouldBe` ( [ [ Auto.Planned (Auto.Checks Nothing) (novUtc 19 23 0) Nothing
                       , Auto.Planned Auto.Vigia (novUtc 19 23 0) (Just (novUtc 20 10 0))
                       , Auto.Planned (Auto.Observer (Just (novUtc 20 1 0))) (novUtc 19 23 0) (Just (novUtc 20 10 0))
                       , Auto.Planned Auto.Memory (novUtc 19 23 0) (Just (novUtc 20 10 0))
                       , Auto.Planned Auto.ManualVigia (novUtc 19 23 0) (Just (novUtc 20 10 0))
                       , Auto.Planned (Auto.Recording Auto.WithoutAccount "Practice 1") (novUtc 19 23 45) (Just (novUtc 20 6 30))
                       , Auto.Planned (Auto.Recording Auto.WithAccount "Practice 1")    (novUtc 19 23 45) (Just (novUtc 20 6 30))
                       , Auto.Planned (Auto.Checks (Just "Practice 1")) (novUtc 19 23 45) Nothing
                       , Auto.Planned (Auto.Recording Auto.WithoutAccount "Practice 2") (novUtc 20 3 15) (Just (novUtc 20 10 0))
                       , Auto.Planned (Auto.Recording Auto.WithAccount "Practice 2")    (novUtc 20 3 15) (Just (novUtc 20 10 0))
                       , Auto.Planned (Auto.Checks (Just "Practice 2")) (novUtc 20 3 15) Nothing
                       ] ]
                   , [ [ Auto.Checks Nothing, Auto.Vigia, Auto.Observer Nothing, Auto.Memory, Auto.ManualVigia
                       , Auto.Recording Auto.WithoutAccount "Practice 3", Auto.Recording Auto.WithAccount "Practice 3"
                       , Auto.Checks (Just "Practice 3")
                       , Auto.Recording Auto.WithoutAccount "Qualifying", Auto.Recording Auto.WithAccount "Qualifying"
                       , Auto.Checks (Just "Qualifying") ]
                     -- Un día con una sola sesión: lo del día a T−90 y su tanda de T−45, como con dos.
                     , [ Auto.Checks Nothing, Auto.Vigia, Auto.Observer Nothing, Auto.Memory, Auto.ManualVigia
                       , Auto.Recording Auto.WithoutAccount "Race", Auto.Recording Auto.WithAccount "Race"
                       , Auto.Checks (Just "Race") ] ]
                   )

    it "Brasil lanzado el jueves 5: viernes, sábado y domingo" $
      gpDays (Auto.gpPlan Auto.capAfterStart (novUtc 5 18 0) gpSeason)
        `shouldBe` [ ("viernes", fromGregorian 2026 11 6, Just (novUtc 6 14 0), ["Practice 1", "Practice 2"])
                   , ("sabado", fromGregorian 2026 11 7, Just (novUtc 7 13 0), ["Practice 3", "Qualifying"])
                   , ("domingo", fromGregorian 2026 11 8, Just (novUtc 8 15 30), ["Race"])
                   ]

    it "a mitad del GP, lo que queda: lo de hoy ya, lo de mañana a T−90; lo que pasó su tope, nada" $
      ( gpDays (Auto.gpPlan Auto.capAfterStart (novUtc 7 17 30) gpSeason)
      , map Auto.gdLabel (Auto.gpPlan Auto.capAfterStart (novUtc 8 0 0) gpSeason)
      , map Auto.gdLabel (Auto.gpPlan Auto.capAfterStart (novUtc 8 23 0) gpSeason)
      )
        `shouldBe` ( [ ("sabado", fromGregorian 2026 11 7, Just (novUtc 7 17 30), ["Practice 3", "Qualifying"])
                     , ("domingo", fromGregorian 2026 11 8, Just (novUtc 8 15 30), ["Race"])
                     ]
                   , ["domingo"]
                   , ["jueves", "viernes", "sabado"]
                   )

    it "lanzado el jueves 19 a las 17:30 de México, lo del día arranca ya y las grabaciones a su hora" $
      map (\p -> (Auto.plPiece p, Auto.plStart p))
          (concatMap (take 6 . Auto.gdPlan) (take 1 (Auto.gpPlan Auto.capAfterStart (novUtc 19 23 30) gpSeason)))
        `shouldBe` [ (Auto.Checks Nothing, novUtc 19 23 30)
                   , (Auto.Vigia, novUtc 19 23 30)
                   , (Auto.Observer (Just (novUtc 20 1 0)), novUtc 19 23 30)
                   , (Auto.Memory, novUtc 19 23 30)
                   , (Auto.ManualVigia, novUtc 19 23 30)
                   , (Auto.Recording Auto.WithoutAccount "Practice 1", novUtc 19 23 45)
                   ]

    it "dayPlan es dayPlanFrom con la hora del lanzamiento" $
      Auto.dayPlanFrom Auto.capAfterStart (atUtc 23 16 0) (atUtc 23 16 0) austinSlots
        `shouldBe` Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots

  describe "Auto.gpSummary" $ do
    it "Las Vegas lanzado el lunes 16: una fila por día con sus sesiones, cuándo arranca y su carpeta" $
      let days = Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason
          folders = map (\d -> Auto.dayFolder (Auto.gdLabel d) (Auto.gdDay d)) days
       in Auto.gpSummary Auto.Desarrollo (Just "Las Vegas Grand Prix") (novUtc 16 18 0) (zip days folders)
            `shouldBe` [ "Las Vegas Grand Prix · 3 días · horas de México (UTC)"
                       , "  Día           Sesiones                Arranca          Carpeta"
                       , "  Jueves 19     P1 18:30, P2 22:00      17:00 (23:00)    dashboardF1-auto-jueves-2026-11-19/"
                       , "  Viernes 20    P3 18:30, Q 22:00       17:00 (23:00)    dashboardF1-auto-viernes-2026-11-20/"
                       , "  Sábado 21     carrera 22:00           20:30 (02:30)    dashboardF1-auto-sabado-2026-11-21/"
                       , "  Cada día, al arrancar: comprobaciones, vigía, observador, memoria y vigía manual (30 s después); por sesión, a T−45,"
                       , "  sus comprobaciones y las dos grabaciones."
                       ]

    it "sin nombre de GP y con un solo día ya empezado: «1 día» y «ahora»" $
      let days = Auto.gpPlan Auto.capAfterStart (novUtc 8 16 0) gpSeason
       in take 3 (Auto.gpSummary Auto.Desarrollo Nothing (novUtc 8 16 0) (zip days ["dashboardF1-auto-domingo-2026-11-08-2"]))
            `shouldBe` [ "1 día · horas de México (UTC)"
                       , "  Día           Sesiones                Arranca          Carpeta"
                       , "  Domingo 8     carrera 11:00           ahora            dashboardF1-auto-domingo-2026-11-08-2/"
                       ]

    it "en «ver», la nota dice que cada día va una tanda de comprobaciones" $
      let days = Auto.gpPlanFor Auto.Ver Auto.capAfterStart (novUtc 16 18 0) gpSeason
       in drop 5 (Auto.gpSummary Auto.Ver Nothing (novUtc 16 18 0) (zip days ["a", "b", "c"]))
            `shouldBe` ["  Cada día, al arrancar: una tanda de comprobaciones (página, cuenta, OpenF1)."]

  describe "Auto: la app de todos (master)" $ do
    it "si alguien contesta se usa; si su unidad está en marcha se espera; si no, se arranca" $
      [ Auto.masterAction answers st
      | answers <- [True, False]
      , st <- [Nothing, Just "active", Just "activating", Just "reloading", Just "inactive", Just "failed"] ]
        `shouldBe` replicate 6 Auto.UseRunning
          <> [Auto.StartMaster, Auto.WaitStarting, Auto.WaitStarting, Auto.WaitStarting, Auto.StartMaster, Auto.StartMaster]

    it "su unidad no es del automatismo: cancela no la para ni bloquea volver a lanzar" $
      ("dashboardF1-auto-" `T.isPrefixOf` Auto.masterUnit, Auto.masterUnit)
        `shouldBe` (False, "dashboardF1-master")

    it "corre el código de ~/MOPER/dashboardF1, o el de DASHBOARDF1_MASTER si no va vacía" $
      map (Auto.masterDir "/home/piloto") [Nothing, Just "", Just "/srv/dashboardF1"]
        `shouldBe` ["/home/piloto/MOPER/dashboardF1", "/home/piloto/MOPER/dashboardF1", "/srv/dashboardF1"]

    it "se arranca como en la guía del GP, desde su carpeta" $
      Auto.masterRunArgs "/run/current-system/sw/bin/nix" "/home/piloto/MOPER/dashboardF1"
        `shouldBe` [ "--user", "--unit=dashboardF1-master", "--description=master en :3000", "--property=KillSignal=SIGINT"
                   , "--working-directory=/home/piloto/MOPER/dashboardF1", "--setenv=OPENF1_LOG=1", "--setenv=PORT=3000"
                   , "--", "/run/current-system/sw/bin/nix", "run", ".#dev" ]

    it "una pieza sin socket se programa sin TELEMETRY_SOCKET" $
      Auto.pieceRunArgs Nothing ["--on-active=1s"] "/bin/auto" "/home/piloto/MOPER/dashboardF1"
          "/tmp/dia" "dashboardF1-auto-x" "vigía" ["--puerto", "3000"]
        `shouldBe` [ "--user", "--unit=dashboardF1-auto-x", "--description=vigía", "--on-active=1s"
                   , "--timer-property=AccuracySec=1s", "--property=KillSignal=SIGINT"
                   , "--working-directory=/home/piloto/MOPER/dashboardF1"
                   , "--", "/bin/auto", "dispara", "/tmp/dia", "vigía", "--puerto", "3000" ]

    it "una pieza con socket lo recibe como TELEMETRY_SOCKET, antes del ejecutable" $
      Auto.pieceRunArgs (Just "/run/user/1000/telemetry.sock") ["--on-active=60s", "--on-unit-active=60s"]
          "/bin/auto" "/home/piloto/MOPER/dashboardF1" "/tmp/dia" "dashboardF1-auto-x" "vigía" []
        `shouldBe` [ "--user", "--unit=dashboardF1-auto-x", "--description=vigía"
                   , "--on-active=60s", "--on-unit-active=60s"
                   , "--timer-property=AccuracySec=1s", "--property=KillSignal=SIGINT"
                   , "--working-directory=/home/piloto/MOPER/dashboardF1"
                   , "--setenv=TELEMETRY_SOCKET=/run/user/1000/telemetry.sock"
                   , "--", "/bin/auto", "dispara", "/tmp/dia", "vigía" ]

    it "antes de arrancarlo se le quita la marca de fallo a su unidad, por su nombre exacto" $
      Auto.masterResetArgs `shouldBe` ["--user", "reset-failed", "dashboardF1-master.service"]

    it "el log de cada día de Las Vegas va de T−90 a su último tope; la noche de la carrera, entera" $
      ( map (Auto.dayLogWindow . Auto.gdPlan) (Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason)
      , Auto.dayLogWindow []
      )
        `shouldBe` ( [ Just (novUtc 19 23 0, novUtc 20 10 0)
                     , Just (novUtc 20 23 0, novUtc 21 10 0)
                     , Just (novUtc 22 2 30, novUtc 22 10 0) ]
                   , Nothing )

    it "en «ver», cada tanda juzga el diario desde la tanda anterior; la primera, las 24 h de antes" $
      Auto.checksLogWindows (novUtc 16 18 0) (Auto.gpPlanFor Auto.Ver Auto.capAfterStart (novUtc 16 18 0) gpSeason)
        `shouldBe` [ Just (novUtc 18 23 0, novUtc 19 23 0)
                   , Just (novUtc 19 23 0, novUtc 20 23 0)
                   , Just (novUtc 20 23 0, novUtc 22 2 30) ]

    it "una tanda cuya hora ya pasó cuenta desde el lanzamiento, y la siguiente sigue donde acabó" $
      take 2 (Auto.checksLogWindows (novUtc 20 0 0) (Auto.gpPlanFor Auto.Ver Auto.capAfterStart (novUtc 20 0 0) gpSeason))
        `shouldBe` [ Just (novUtc 19 0 0, novUtc 20 0 0)
                   , Just (novUtc 20 0 0, novUtc 20 23 0) ]

    it "un día sin tanda de arranque no tiene tramo, y el siguiente vuelve a las 24 h de antes" $
      let days = Auto.gpPlanFor Auto.Ver Auto.capAfterStart (novUtc 16 18 0) gpSeason
          gutted = [d {Auto.gdPlan = if i == (1 :: Int) then [] else Auto.gdPlan d} | (i, d) <- zip [0 ..] days]
       in Auto.checksLogWindows (novUtc 16 18 0) gutted
            `shouldBe` [ Just (novUtc 18 23 0, novUtc 19 23 0)
                       , Nothing
                       , Just (novUtc 21 2 30, novUtc 22 2 30) ]

    it "el tramo solo llega a la tanda que no trae el suyo; las demás piezas, igual" $
      let own = Just (novUtc 19 23 0, novUtc 20 10 0)
          given = Just (novUtc 18 23 0, novUtc 19 23 0)
          checks = Auto.Planned (Auto.Checks Nothing) (novUtc 19 23 0) Nothing
          vigia = Auto.Planned Auto.Vigia (novUtc 19 23 0) (Just (novUtc 20 10 0))
          bare = Auto.dispatchFor storeTools 3000 [] [checks] checks
       in ( Auto.diJournal (Auto.withJournal given checks bare)
          , Auto.diJournal (Auto.withJournal given checks bare {Auto.diJournal = own})
          , Auto.diJournal (Auto.withJournal given vigia bare)
          )
            `shouldBe` (given, own, Nothing)

    it "journalctl saca ese tramo, en UTC y con las líneas tal cual" $
      Auto.journalArgs (novUtc 19 23 0, novUtc 20 10 0)
        `shouldBe` [ "--user", "-u", "dashboardF1-master", "--since", "2026-11-19 23:00:00 UTC"
                   , "--until", "2026-11-20 10:00:00 UTC", "--no-pager", "-o", "cat" ]

    it "su línea en resumen.txt, que la vista no toma por una pieza" $
      ( map (Auto.masterLine (novUtc 19 23 0)) [Auto.UseRunning, Auto.WaitStarting, Auto.StartMaster]
      , Auto.expectedPending (map (Auto.masterLine (novUtc 19 23 0)) [Auto.StartMaster, Auto.UseRunning])
      )
        `shouldBe` ( [ "17:00 (23:00) usa      master en :3000 (ya contestaba)"
                     , "17:00 (23:00) espera   master en :3000: dashboardF1-master está arrancando"
                     , "17:00 (23:00) arranca  master en :3000 como dashboardF1-master" ]
                   , [] )

    it "si systemd-run no la arranca, su línea lleva el error, y la vista no la toma por una pieza" $
      ( Auto.masterFailLine (novUtc 19 23 0) "Failed to start transient service unit"
      , Auto.expectedPending [Auto.masterFailLine (novUtc 19 23 0) "x"]
      )
        `shouldBe` ("17:00 (23:00) falla    master en :3000 no arranca: Failed to start transient service unit", [])

    it "su unidad está en marcha mientras arranca, corre o recarga; parada, fallida o inexistente, no" $
      map Auto.masterUnitRunning [Just "active", Just "activating", Just "reloading", Just "inactive", Just "failed", Just "deactivating", Nothing]
        `shouldBe` [True, True, True, False, False, False, False]

    it "se espera hasta 10 minutos, de 30 en 30 segundos" $
      (Auto.masterWaitStep, Auto.masterWaitStep * Auto.masterWaitTries) `shouldBe` (30, 600)

    it "solo las tandas llevan el tramo del diario del día, el de T−90 al último tope" $
      let days = Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason
          orders d = map (Auto.dispatchFor storeTools 3000 (Auto.gdSlots d) (Auto.gdPlan d)) (Auto.gdPlan d)
       in ( [ (Auto.plPiece p, Auto.diJournal o) | d <- take 1 days, (p, o) <- zip (Auto.gdPlan d) (orders d), isJust (Auto.diJournal o) ]
          , [ Auto.plPiece p | d <- days, (p, o) <- zip (Auto.gdPlan d) (orders d), isNothing (Auto.diJournal o), Auto.Checks Nothing == Auto.plPiece p ]
          )
            `shouldBe` ( [ (Auto.Checks Nothing, Just (novUtc 19 23 0, novUtc 20 10 0))
                         , (Auto.Checks (Just "Practice 1"), Just (novUtc 19 23 0, novUtc 20 10 0))
                         , (Auto.Checks (Just "Practice 2"), Just (novUtc 19 23 0, novUtc 20 10 0)) ]
                       , [] )

    it "la mirada horaria: su unidad es del automatismo, se programa como la relectura y se quita igual" $
      let programmed = [Auto.masterWatchLine (novUtc 16 18 0) 60]
       in ( Auto.masterWatchUnit "dashboardF1-auto-jueves-2026-11-19"
          , programmed
          , Auto.expectedPending programmed
          , Auto.expectedPending (programmed <> [Auto.quitLine (novUtc 22 10 0) Auto.masterWatchLabel])
          )
            `shouldBe` ( "dashboardF1-auto-jueves-2026-11-19-master"
                       , ["12:00 (18:00) programa master cada hora · cada 60 min"]
                       , ["master cada hora"]
                       , [] )

    it "escribe en la carpeta del día de México en curso; entre días, en la del siguiente; después del último, en la suya" $
      let thu = fromGregorian 2026 11 19
          sat = fromGregorian 2026 11 21
          folders = [(sat, "dashboardF1-auto-sabado-2026-11-21"), (thu, "dashboardF1-auto-jueves-2026-11-19")]
       in map (`Auto.folderInCourse` folders) [novUtc 19 23 0, novUtc 20 10 0, novUtc 22 2 30, novUtc 23 0 0, novUtc 18 12 0]
            <> [Auto.folderInCourse (novUtc 19 23 0) []]
            `shouldBe` [ Just "dashboardF1-auto-jueves-2026-11-19"   -- jueves 17:00 de México
                       , Just "dashboardF1-auto-sabado-2026-11-21"   -- viernes 04:00: el día siguiente con carpeta
                       , Just "dashboardF1-auto-sabado-2026-11-21"   -- sábado 20:30
                       , Just "dashboardF1-auto-sabado-2026-11-21"   -- domingo 18:00: pasado el último
                       , Just "dashboardF1-auto-jueves-2026-11-19"   -- miércoles: el siguiente
                       , Nothing ]

  -- Reprogramar, con la Q de Las Vegas leída el viernes 20 a las 19:00 de México (la P3 ya corre).
  describe "Auto: reprogramar" $ do
    let fri = fromGregorian 2026 11 20
        sat = fromGregorian 2026 11 21
        qAt t = Auto.Slot "Qualifying" t
        vegasQ = qAt (novUtc 21 4 0)
        moveQ t = map (\s -> if s == vegasQ then qAt t else s) gpSeason
        readAt = novUtc 21 1 0
        pendingThen =
          [(fri, Auto.pieceSlug p) | p <- [Auto.Recording Auto.WithoutAccount "Qualifying", Auto.Recording Auto.WithAccount "Qualifying", Auto.Checks (Just "Qualifying")]]
            <> [ (sat, Auto.pieceSlug p)
               | p <- [ Auto.Checks Nothing, Auto.Vigia, Auto.Observer Nothing, Auto.Memory, Auto.ManualVigia
                      , Auto.Recording Auto.WithoutAccount "Race", Auto.Recording Auto.WithAccount "Race", Auto.Checks (Just "Race") ] ]
        steps moves = Auto.replan Auto.capAfterStart readAt vegasSlots moves pendingThen

    it "solo se mueve lo que cambió: las de otro GP, las que faltan y las de más no cuentan; sin respuesta, nada" $
      ( Auto.slotMoves vegasSlots (Just (moveQ (novUtc 21 19 0) <> [Auto.Slot "Sprint" (novUtc 21 20 0)]))
      , map (Auto.slotMoves vegasSlots) [Just gpSeason, Just (filter (/= vegasQ) gpSeason), Nothing]
      )
        `shouldBe` ([Auto.Move "Qualifying" (novUtc 21 4 0) (novUtc 21 19 0)], [[], [], []])

    it "la Q del viernes al sábado: se cancela el viernes y el sábado arranca a T−90 de la Q; la carrera, igual" $
      steps [Auto.Move "Qualifying" (novUtc 21 4 0) (novUtc 21 19 0)]
        `shouldBe` [ Auto.Unschedule fri (Auto.Recording Auto.WithoutAccount "Qualifying")
                   , Auto.Unschedule fri (Auto.Recording Auto.WithAccount "Qualifying")
                   , Auto.Unschedule fri (Auto.Checks (Just "Qualifying"))
                   , Auto.Unschedule sat (Auto.Checks Nothing)
                   , Auto.Unschedule sat Auto.Vigia
                   , Auto.Unschedule sat (Auto.Observer Nothing)
                   , Auto.Unschedule sat Auto.Memory
                   , Auto.Unschedule sat Auto.ManualVigia
                   , Auto.Schedule sat (Auto.Planned (Auto.Checks Nothing) (novUtc 21 17 30) Nothing)
                   , Auto.Schedule sat (Auto.Planned Auto.Vigia (novUtc 21 17 30) (Just (novUtc 22 10 0)))
                   , Auto.Schedule sat (Auto.Planned (Auto.Observer Nothing) (novUtc 21 17 30) (Just (novUtc 22 10 0)))
                   , Auto.Schedule sat (Auto.Planned Auto.Memory (novUtc 21 17 30) (Just (novUtc 22 10 0)))
                   , Auto.Schedule sat (Auto.Planned Auto.ManualVigia (novUtc 21 17 30) (Just (novUtc 22 10 0)))
                   , Auto.Schedule sat (Auto.Planned (Auto.Recording Auto.WithoutAccount "Qualifying") (novUtc 21 18 15) (Just (novUtc 22 1 0)))
                   , Auto.Schedule sat (Auto.Planned (Auto.Recording Auto.WithAccount "Qualifying") (novUtc 21 18 15) (Just (novUtc 22 1 0)))
                   , Auto.Schedule sat (Auto.Planned (Auto.Checks (Just "Qualifying")) (novUtc 21 18 15) Nothing)
                   ]

    it "un retraso del mismo día: solo lo de esa sesión, en su carpeta" $
      steps [Auto.Move "Qualifying" (novUtc 21 4 0) (novUtc 21 4 30)]
        `shouldBe` [ Auto.Unschedule fri (Auto.Recording Auto.WithoutAccount "Qualifying")
                   , Auto.Unschedule fri (Auto.Recording Auto.WithAccount "Qualifying")
                   , Auto.Unschedule fri (Auto.Checks (Just "Qualifying"))
                   , Auto.Schedule fri (Auto.Planned (Auto.Recording Auto.WithoutAccount "Qualifying") (novUtc 21 3 45) (Just (novUtc 21 10 30)))
                   , Auto.Schedule fri (Auto.Planned (Auto.Recording Auto.WithAccount "Qualifying") (novUtc 21 3 45) (Just (novUtc 21 10 30)))
                   , Auto.Schedule fri (Auto.Planned (Auto.Checks (Just "Qualifying")) (novUtc 21 3 45) Nothing)
                   ]

    it "lo que ya corre no se toca, y su movimiento no se cuenta; sin movimientos, nada" $
      let p3Late = [Auto.Move "Practice 3" (novUtc 21 0 30) (novUtc 21 0 50)]
       in (steps p3Late, Auto.reportedMoves p3Late (steps p3Late), steps [])
            `shouldBe` ([], [], [])

    it "la línea va en la carpeta del día de antes y en la del nuevo, en hora de México" $
      let qToSat = Auto.Move "Qualifying" (novUtc 21 4 0) (novUtc 21 19 0)
       in ( Auto.reportedMoves [qToSat] (steps [qToSat])
          , Auto.moveDays qToSat
          , Auto.moveDays qToSat {Auto.mvTo = novUtc 21 4 30}
          , Auto.moveLine readAt qToSat
          )
            `shouldBe` ( [qToSat], [fri, sat], [fri]
                       , "19:00 (01:00) reprograma Q · vie 22:00 → sáb 13:00" )

  describe "Auto: la relectura de horas" $ do
    let fri = fromGregorian 2026 11 20
        thu = fromGregorian 2026 11 19
        folders = [(thu, "dashboardF1-auto-jueves-2026-11-19"), (fri, "dashboardF1-auto-viernes-2026-11-20-2")]

    it "lo pendiente sale de los temporizadores que esperan, con su día y su pieza; la de -2 es la suya" $
      Auto.pendingKeys folders
          [ Auto.TimerRow "dashboardF1-auto-viernes-2026-11-20-2-grabacion-q.timer" (Just 1)
          , Auto.TimerRow "dashboardF1-auto-viernes-2026-11-20-2-vigia.timer" Nothing
          , Auto.TimerRow "dashboardF1-auto-jueves-2026-11-19-relectura.timer" (Just 1)
          , Auto.TimerRow "dashboardF1-auto-viernes-2026-11-20-comprobaciones-q.timer" (Just 1)
          , Auto.TimerRow "dashboardF1-auto-viernes-2026-11-20-2-grabacion-q.service" (Just 1)
          ]
        `shouldBe` [(fri, "grabacion-q"), (thu, "relectura")]

    it "un día sin carpeta gana una al lado de las que hay; uno con carpeta conserva la suya" $
      ( Auto.folderFor "sabado" ["dashboardF1-auto-sabado-2026-11-21"] folders (fromGregorian 2026 11 21)
      , Auto.folderFor "viernes" [] folders fri
      , Auto.dayLabel (fromGregorian 2026 11 21)
      )
        `shouldBe` ( folders <> [(fromGregorian 2026 11 21, "dashboardF1-auto-sabado-2026-11-21-2")]
                   , folders
                   , "sabado" )

    let launched = novUtc 19 18 0
        st =
          Auto.GpState
            { Auto.gsSlots = vegasSlots
            , Auto.gsPort = 3000
            , Auto.gsTools = storeTools
            , Auto.gsNix = "/run/current-system/sw/bin/nix"
            , Auto.gsMasterDir = "/home/piloto/MOPER/dashboardF1"
            , Auto.gsLog = Nothing
            , Auto.gsCapSeconds = 21600
            , Auto.gsEnsayo = False
            , Auto.gsCalendario = Just "/tmp/cal.json"
            , Auto.gsFolders = folders
            , Auto.gsMode = Just Auto.Desarrollo
            , Auto.gsCancelled = False
            , Auto.gsLaunched = Just launched
            , Auto.gsRelectura = Just 5
            }
        -- El último tope de 'st': la carrera (domingo 22, 04:00 UTC) más seis horas.
        lastCap = novUtc 22 10 0
        friNight = novUtc 20 15 0

    it "gp.json se lee como se escribió, también en «ver» y cancelado" $
      let other = st {Auto.gsMode = Just Auto.Ver, Auto.gsCancelled = True}
       in map (eitherDecode . encode) [st, other] `shouldBe` [Right st, Right other]

    it "un gp.json de antes, sin modo, cancelado, lanzado ni relectura, se lee: sin modo, sin cancelar, sin hora y sin minutos" $
      let old = case toJSON st of
            Object o -> Object (foldr KM.delete o ["modo", "cancelado", "lanzado", "relectura"])
            v        -> v
       in parseEither parseJSON old
            `shouldBe` Right st
              {Auto.gsMode = Nothing, Auto.gsCancelled = False, Auto.gsLaunched = Nothing, Auto.gsRelectura = Nothing}

    it "la mirada y la relectura se repiten cada hora; con --relectura, la relectura a su paso y la mirada solo en un ensayo" $
      [Auto.repeatMinutes e r | e <- [False, True], r <- [Nothing, Just 5]]
        `shouldBe` [(60, 60), (60, 5), (60, 60), (5, 5)]

    it "un modo que no se conoce es como no tenerlo" $
      let unknown = case toJSON st of
            Object o -> Object (KM.insert "modo" (String "otro") o)
            v        -> v
       in fmap Auto.gsMode (parseEither parseJSON unknown) `shouldBe` Right Nothing

    it "vuelve el GP sin cancelar, con modo y con el tope por llegar; justo en el tope, ya no" $
      ( Auto.liveGp friNight [st]
      , Auto.liveGp (addUTCTime (-1) lastCap) [st]
      , Auto.liveGp lastCap [st]
      )
        `shouldBe` (Just st, Just st, Nothing)

    it "no vuelve el cancelado, ni el que no dice su modo, ni el que no tiene sesiones; sin ninguno, nada" $
      ( Auto.liveGp friNight [st {Auto.gsCancelled = True}]
      , Auto.liveGp friNight [st {Auto.gsMode = Nothing}]
      , Auto.liveGp friNight [st {Auto.gsSlots = []}]
      , Auto.liveGp friNight []
      )
        `shouldBe` (Nothing, Nothing, Nothing, Nothing)

    it "entre varios vivos vuelve el lanzado más tarde, venga en el orden que venga; sin hora es el más viejo" $
      let later = st {Auto.gsPort = 3001, Auto.gsLaunched = Just (addUTCTime 3600 launched)}
          undated = st {Auto.gsPort = 3002, Auto.gsLaunched = Nothing}
          cancelled = st {Auto.gsPort = 3003, Auto.gsCancelled = True, Auto.gsLaunched = Just (addUTCTime 7200 launched)}
       in ( Auto.liveGp friNight [st, later, undated, cancelled]
          , Auto.liveGp friNight [cancelled, undated, later, st]
          , Auto.liveGp friNight [undated, st]
          , Auto.liveGp friNight [undated]
          )
            `shouldBe` (Just later, Just later, Just st, Just undated)

    it "un ensayo vivo vuelve como cualquier GP, con su tope de un cuarto de hora" $
      let rehearsal =
            st { Auto.gsSlots = [Auto.Slot "Practice 1" (novUtc 10 17 30)]
               , Auto.gsCapSeconds = 900
               , Auto.gsEnsayo = True
               , Auto.gsMode = Just Auto.Ver }
       in (Auto.liveGp (novUtc 10 17 44) [rehearsal], Auto.liveGp (novUtc 10 17 45) [rehearsal])
            `shouldBe` (Just rehearsal, Nothing)

    it "puede volver hasta su tope el que no se canceló y dice su modo" $
      ( map (`Auto.gpAlive` st) [friNight, addUTCTime (-1) lastCap, lastCap]
      , map (Auto.gpAlive friNight) [st {Auto.gsCancelled = True}, st {Auto.gsMode = Nothing}]
      )
        `shouldBe` ([True, True, False], [False, False])

    it "cancela, sin nada programado, enseña el GP que volvería: carpeta, modo y cuándo se lanzó" $
      let first = "dashboardF1-auto-jueves-2026-11-19"
          second = "dashboardF1-auto-ensayo-2026-11-10"
          rehearsal = st {Auto.gsMode = Just Auto.Ver, Auto.gsLaunched = Nothing}
       in ( Auto.returningLines [(first, st)]
          , Auto.returningQuestion [(first, st)]
          , Auto.returningLines [(second, rehearsal), (first, st)]
          , Auto.returningQuestion [(second, rehearsal), (first, st)]
          )
            `shouldBe` ( [ "No hay nada programado, pero este GP volvería al encender el PC:"
                         , "  dashboardF1-auto-jueves-2026-11-19 · desarrollo · lanzado jue 19 12:00 (18:00)" ]
                       , "¿Cancelarlo? [s/N] "
                       , [ "No hay nada programado, pero estos GP volverían al encender el PC:"
                         , "  dashboardF1-auto-ensayo-2026-11-10 · ver"
                         , "  dashboardF1-auto-jueves-2026-11-19 · desarrollo · lanzado jue 19 12:00 (18:00)" ]
                       , "¿Cancelarlos? [s/N] " )

    it "al volver tras un apagado, la línea del resumen y lo que dice el arranque" $
      let back = novUtc 20 5 5
          day = Auto.GpDay "viernes" fri [] [Auto.Planned Auto.Vigia back Nothing]
       in ( Auto.returnLine back st
          , Auto.returnLine back st {Auto.gsLaunched = Nothing}
          , Auto.returnHeader "dashboardF1-auto-jueves-2026-11-19" st
          , Auto.returnDayLine day "dashboardF1-auto-viernes-2026-11-20-2"
          , Auto.returnDayLine day {Auto.gdPlan = replicate 9 (Auto.Planned Auto.Vigia back Nothing)} "dashboardF1-auto-viernes-2026-11-20-2"
          )
            `shouldBe` ( "23:05 (05:05) vuelve   tras un apagado · lanzado jue 19 12:00 (18:00)"
                       , "23:05 (05:05) vuelve   tras un apagado"
                       , "Vuelve el GP de dashboardF1-auto-jueves-2026-11-19 (desarrollo), lanzado jue 19 12:00 (18:00)."
                       , "viernes 20: dashboardF1-auto-viernes-2026-11-20-2, 1 pieza"
                       , "viernes 20: dashboardF1-auto-viernes-2026-11-20-2, 9 piezas" )

    it "al volver a media sesión, el día en curso sigue en el plan y conserva su carpeta" $
      let back = novUtc 20 5 5
          days = Auto.gpPlanFor Auto.Desarrollo Auto.capAfterStart back vegasSlots
          kept = foldl (\fs d -> Auto.folderFor (Auto.gdLabel d) [] fs (Auto.gdDay d)) folders days
       in (map Auto.gdDay days, take 2 kept)
            `shouldBe` ([thu, fri, fromGregorian 2026 11 21], folders)

    it "acaba con el último tope del GP; sin sesiones, ya acabó" $
      (Auto.gpLastCap Auto.capAfterStart vegasSlots, Auto.gpLastCap Auto.capAfterStart [])
        `shouldBe` (Just (novUtc 22 10 0), Nothing)

    it "programada, la vista la da por pendiente; quitada, ya no, sin borrar lo demás" $
      let programmed = [Auto.relecturaLine (novUtc 16 18 0) 60, Auto.programLine (novUtc 16 18 0) (Auto.Planned Auto.Vigia (novUtc 19 23 0) Nothing)]
       in ( programmed
          , Auto.expectedPending programmed
          , Auto.expectedPending (programmed <> [Auto.quitLine (novUtc 22 10 0) Auto.relecturaLabel])
          , Auto.relecturaUnit "dashboardF1-auto-jueves-2026-11-19"
          )
            `shouldBe` ( [ "12:00 (18:00) programa relectura de horas · cada 60 min"
                         , "12:00 (18:00) programa vigía · 17:00 (23:00)" ]
                       , ["relectura de horas", "vigía"]
                       , ["vigía"]
                       , "dashboardF1-auto-jueves-2026-11-19-relectura" )

  describe "Auto.sessionFinalised" $ do
    it "solo la sesión con ESE nombre y en Finalised, oído o deducido" $
      -- La P1 finalizada sigue en /api/live cuando arranca la grabación de la P2: si
      -- el nombre no contara, la P2 pararía al arrancar.
      map (Auto.sessionFinalised (atUtc 23 22 0) practice2Slot)
          [ Just (liveOf "Practice 2" SessionFinalised Derived)
          , Just (liveOf "Practice 2" SessionFinalised Heard)
          , Just (liveOf "Practice 1" SessionFinalised Heard)
          , Just (liveOf "Practice 2" SessionChequered Heard)
          , Nothing
          ]
        `shouldBe` [True, True, False, False, False]

    it "antes de su hora no cuenta: la «Race» acabada de la carrera anterior (ensayo de la 95)" $
      -- Un día sin GP, /api/live enseñaba la carrera anterior acabada y la grabación de
      -- un ensayo llamado «carrera» paró al primer minuto.
      let race = Auto.Slot "Race" (atUtc 25 20 0)
          previous = Just (liveOf "Race" SessionFinalised Derived)
       in ( map (\t -> Auto.sessionFinalised t race previous) [atUtc 25 19 15, atUtc 25 19 59, atUtc 25 20 0]
          , Auto.recordingStep (atUtc 25 19 16) (Just (atUtc 26 2 0)) race previous (writing True 1 (atUtc 25 19 16))
          )
            `shouldBe` ([False, False, True], Auto.KeepRecording)

  describe "Auto.vigiaStep" $ do
    it "para tras el Finalised de la última sesión y CINCO minutos seguidos de 200" $
      map (Auto.vigiaDone . runVigia)
          [ finalP2 : replicate 4 quiet200
          , finalP2 : replicate 5 quiet200
          ]
        `shouldBe` [False, True]

    it "un minuto sin 200 vuelve a contar de cero" $
      Auto.vigiaDone (runVigia (finalP2 : replicate 3 quiet200 ++ [(Nothing, Just 401)] ++ replicate 4 quiet200))
        `shouldBe` False

    it "los 200 antes del Finalised, o el Finalised de otra sesión, no cuentan" $
      map runVigia
          [ replicate 10 runningP2
          , (Just (liveOf "Practice 1" SessionFinalised Heard), Just 200) : replicate 10 runningP2
          ]
        `shouldBe` [Auto.Watching, Auto.Watching]

    it "el Finalised de la última sesión antes de su hora no cuenta" $
      uncurry (Auto.vigiaStep (atUtc 23 16 0) practice2Slot) quiet200 Auto.Watching
        `shouldBe` Auto.Watching

  describe "Auto.openf1Verdict" $
    it "200 OK; 401 (cerrado) y 429 (ritmo) son AVISO; lo demás y sin respuesta, FALLA" $
      map Auto.openf1Verdict [Just 200, Just 401, Just 429, Just 500, Nothing]
        `shouldBe` [Auto.Ok, Auto.Aviso, Auto.Aviso, Auto.Falla, Auto.Falla]

  describe "Auto.countLog y logCheck" $ do
    it "los 429 de OpenF1 y los cortes del feed no son errores (líneas de un log de GP)" $
      Auto.countLog gpLogLines `shouldBe` Auto.LogCount 0 1 6

    it "las líneas de Jolpica no cuentan, aunque digan «error» o 429; las mismas de OpenF1, sí" $ do
      let jolpica =
            [ "backend | 2026-11-19T18:41:03.556Z [jolpica] 2026/15/driverStandings/ 429 0.120 s: {\"error\": \"rate\"}"
            , "backend | 2026-11-19T18:41:04.001Z [jolpica] 2026/races.json --- 30.001 s: ConnectionFailure error"
            ]
      Auto.countLog jolpica `shouldBe` Auto.LogCount 0 0 0
      Auto.countLog (map (T.replace "[jolpica]" "[openf1]") jolpica) `shouldBe` Auto.LogCount 1 1 0

    it "«Socket closed» es un corte del feed: sus cuatro líneas con «error», ninguna error" $
      Auto.countLog socketClosedLines `shouldBe` Auto.LogCount 0 0 4

    it "la conexión al feed que no abre es un corte: sus dos líneas de «urlopen error», ninguna error" $
      Auto.countLog feedRefusedLines `shouldBe` Auto.LogCount 0 0 2

    it "un error de verdad es FALLA aunque haya avisos; solo avisos, AVISO; nada, OK" $
      map (fst . Auto.logCheck . Auto.countLog)
          [ "src/Handler/Live.hs:12:3: error: [GHC-88464]" : gpLogLines
          , gpLogLines
          , ["backend | 2026-10-23T16:00:01.200Z [openf1] meetings?year=2026 200 0.412 s"]
          ]
        `shouldBe` [Auto.Falla, Auto.Aviso, Auto.Ok]

    it "solo cuenta la instancia que corre: lo de antes del último arranque no" $
      -- Malasia se reinició a las 06:07 UTC: un error de antes no puede dejar FALLA
      -- a la instancia nueva. La línea de arranque es la del log, tal cual.
      Auto.countLog
          (Auto.sinceLastStart
             ( "src/Handler/Live.hs:12:3: error: [GHC-88464]"
             : "backend | 2026-10-02T06:07:25Z F1 Dashboard backend en http://localhost:3000/"
             : take 1 gpLogLines
             ))
        `shouldBe` Auto.LogCount 0 1 0

    it "sin línea de arranque, el log entero" $
      Auto.sinceLastStart gpLogLines `shouldBe` gpLogLines

    it "el detalle dice cuántas de cada clase" $
      snd (Auto.logCheck (Auto.LogCount 0 3 6))
        `shouldBe` "0 con «error», 3 de OpenF1 429, 6 de cortes del feed"

  describe "Auto: las líneas de los ficheros" $ do
    it "comprobaciones.txt: hora de México y UTC, palabra, qué y detalle" $
      Auto.checkLine (addUTCTime 11 (atUtc 23 16 2)) Auto.Ok "instancia" "master en :3000 responde"
        `shouldBe` "10:02:11 (16:02:11) OK     instancia   master en :3000 responde"

    it "resumen.txt: al minuto, con el verbo alineado" $
      map (uncurry (Auto.eventLine (atUtc 23 16 45))) [("arranca", "vigía"), ("para", "grabación P1")]
        `shouldBe` [ "10:45 (16:45) arranca  vigía"
                   , "10:45 (16:45) para     grabación P1"
                   ]

    it "vigia.txt tiene la forma de la línea del vigía manual, para compararlas" $
      map Auto.vigiaLine
          [ Auto.VigiaReading (atUtc 23 17 31) (Just "live") (Just "feed") (Just "2026-10-23T17:31:00Z")
              (Just ((liveOf "Practice 1" SessionStarted Heard) {liveRows = [emptyLiveRow, emptyLiveRow]}))
              0.0042 (Just 401)
          , Auto.VigiaReading (atUtc 23 17 32) Nothing Nothing Nothing Nothing 60.0 Nothing
          ]
        `shouldBe` [ "17:31:00 live=live/feed fetched=2026-10-23T17:31:00Z sesion=Practice 1 estado=Started vuelta=- filas=2 t=0.004200s openf1=401"
                   , "17:32:00 live=-/- fetched=- sesion=- estado=- vuelta=- filas=0 t=60.000000s openf1=000"
                   ]

    it "la línea del vigía en palabras, con la línea real del 10 de octubre" $
      Auto.vigiaWords "09:59:20 live=fresh/feed fetched=- sesion=Sprint estado=Started vuelta=11 filas=22 t=1.859218s openf1=401"
        `shouldBe` "vigía 03:59 (09:59): Sprint · Started · vuelta 11 · 22 filas · feed (fresh) · OpenF1 401 · 1,9 s"

    it "lo que falta dice «sin …»; sin instancia, solo eso y OpenF1" $
      map Auto.vigiaWords
          [ "16:21:00 live=recent/openf1 fetched=2026-10-23T16:20:00Z sesion=Practice 1 estado=- vuelta=- filas=1 t=0.081000s openf1=200"
          , "17:10:00 live=-/- fetched=- sesion=- estado=- vuelta=- filas=0 t=30.000000s openf1=200"
          , "03:00:00 live=fresh/feed fetched=- sesion=- estado=- vuelta=- filas=0 t=0.004000s openf1=000"
          ]
        `shouldBe` [ "vigía 10:21 (16:21): Practice 1 · sin estado · sin vuelta · 1 fila · openf1 (recent) · OpenF1 200 · 0,1 s"
                   , "vigía 11:10 (17:10): no contesta ninguna instancia · OpenF1 200"
                   , "vigía 21:00 (03:00): sin sesión · sin estado · sin vuelta · 0 filas · feed (fresh) · OpenF1 sin respuesta · 0,0 s"
                   ]

    it "lo que escribe el vigía se vuelve a leer en palabras; una línea con otra forma sale tal cual" $
      ( Auto.vigiaWords (Auto.vigiaLine (Auto.vigiaReading (atUtc 23 17 31) 0.0042 (Just practice1Reply) (Just 200)))
      , Auto.vigiaWords "vigía manual sin la forma"
      )
        `shouldBe` ( "vigía 11:31 (17:31): Practice 1 · Started · sin vuelta · 0 filas · feed (fresh) · OpenF1 200 · 0,0 s"
                   , "vigía vigía manual sin la forma"
                   )

    it "la lectura del minuto: sin respuesta no hay tabla; un cuerpo que no se entiende, tampoco, pero contestó" $
      map (\r -> let v = Auto.vigiaReading (atUtc 23 17 31) 1 r Nothing in (Auto.vrOrigin v, isJust (Auto.vrTable v)))
          [Just practice1Reply, Nothing, Just practice1Reply {Auto.lrBody = "<html>"}]
        `shouldBe` [(Just "fresh", True), (Nothing, False), (Just "fresh", False)]

    it "el .json de cada minuto lleva la hora UTC, como el manual" $
      Auto.vigiaJsonName (addUTCTime 5 (atUtc 23 16 5)) `shouldBe` "160505.json"

    it "cómo para el vigía, y lo que arranca o para no cambia lo pendiente" $
      ( map (Auto.vigiaStopLine (atUtc 23 22 20)) [Auto.VigiaQuiet, Auto.VigiaCapped, Auto.VigiaCancelled]
      , Auto.expectedPending
          [ Auto.programLine (atUtc 23 16 0) (Auto.Planned Auto.Vigia (atUtc 23 16 0) Nothing)
          , Auto.startLine (atUtc 23 16 0) "vigía"
          , Auto.vigiaStopLine (atUtc 23 22 20) Auto.VigiaQuiet
          ]
      )
        `shouldBe` ( [ "16:20 (22:20) para     vigía (OpenF1 en 200 cinco min)"
                     , "16:20 (22:20) para     vigía (tope)"
                     , "16:20 (22:20) para     vigía (cancelado)"
                     ]
                   , []
                   )

    it "la carpeta del día" $
      Auto.dayFolder "viernes" austinFriday `shouldBe` "dashboardF1-auto-viernes-2026-10-23"

  describe "Auto: lo que recibe cada pieza al disparar" $ do
    it "el vigía mira la última sesión del día; el observador lleva el lector y su pausa; cada grabación, la suya y el grabador; todos, la instancia y su tope" $
      let plan = Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots
       in map (Auto.dispatchArgs . Auto.dispatchFor storeTools 3001 austinSlots plan . (plan !!)) [0, 1, 2, 5]
            `shouldBe` [ ["--puerto", "3001", "--diario", "2026-10-23T16:00:00Z", "2026-10-24T03:00:00Z"]
                       , [ "--puerto", "3001", "--tope", "2026-10-24T03:00:00Z", "--sesion", "Practice 2"
                         , "--inicio", "2026-10-23T21:00:00Z" ]
                       , [ "--puerto", "3001", "--tope", "2026-10-24T03:00:00Z", "--lector", T.pack storeReader
                         , "--pausa", "2026-10-23T18:00:00Z" ]
                       , [ "--puerto", "3001", "--tope", "2026-10-23T23:30:00Z", "--sesion", "Practice 1"
                         , "--inicio", "2026-10-23T17:30:00Z", "--grabador", T.pack storeRecorder ]
                       ]

    it "la memoria y el vigía manual llevan su guion y el tope del día, sin sesión que mirar" $
      let plan = Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots
       in map (Auto.dispatchArgs . Auto.dispatchFor storeTools 3001 austinSlots plan . (plan !!)) [3, 4]
            `shouldBe` [ ["--puerto", "3001", "--tope", "2026-10-24T03:00:00Z", "--guion", T.pack storeMemory]
                       , ["--puerto", "3001", "--tope", "2026-10-24T03:00:00Z", "--guion", T.pack storeManualVigia]
                       ]

    it "lo que se programa se vuelve a leer igual al disparar (ida y vuelta)" $
      let plan = Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots
          dispatches = map (Auto.dispatchFor storeTools 3000 austinSlots plan) plan
       in map (Auto.parseDispara . Auto.dispatchArgs) dispatches `shouldBe` map Right dispatches

    it "la sesión que mira, con su hora; sin la hora no hay sesión que mirar" $
      let plan = Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots
          vigia = Auto.dispatchFor storeTools 3000 austinSlots plan (plan !! 1)
       in (Auto.watchedSlot vigia, Auto.watchedSlot vigia {Auto.diStart = Nothing})
            `shouldBe` (Just practice2Slot, Nothing)

    it "sin puerto, o con algo que no entiende, no dispara" $
      map (isLeft . Auto.parseDispara)
          [[], ["--puerto", "x"], ["--puerto", "3000", "--tope", "mañana"], ["--puerto", "3000", "--inicio", "x"], ["--otra"]]
        `shouldBe` [True, True, True, True, True]

    it "pregunta primero a la del lanzamiento y después a la otra" $
      map (Auto.askOrder [3000, 3001]) [3000, 3001] `shouldBe` [[3000, 3001], [3001, 3000]]

    it "cada cambio de quién contesta deja su línea, también al volver y al no contestar nadie" $
      map (uncurry (Auto.instanceChange (atUtc 23 17 10) "vigía"))
          [(Just 3000, Just 3000), (Just 3000, Just 3001), (Just 3001, Just 3000), (Just 3001, Nothing), (Nothing, Nothing)]
        `shouldBe` [ Nothing
                   , Just "11:10 (17:10) cambia   vigía a clon en :3001"
                   , Just "11:10 (17:10) cambia   vigía a master en :3000"
                   , Just "11:10 (17:10) pierde   vigía: no contesta ninguna instancia"
                   , Nothing
                   ]

  describe "Auto: la grabación" $ do
    it "un fichero por vez, -2, -3… al relanzar, y un solo .log por sesión" $
      ( map (Auto.recordingFile Auto.WithoutAccount "Practice 1") [1, 2, 6]
      , Auto.recordingLog Auto.WithoutAccount "Race"
      )
        `shouldBe` (["grabacion-p1.txt", "grabacion-p1-2.txt", "grabacion-p1-6.txt"], "grabacion-carrera.log")

    it "la grabación con cuenta: su fichero, su .log, su unidad y su nombre llevan «cuenta»" $
      ( map (Auto.recordingFile Auto.WithAccount "Practice 1") [1, 2]
      , Auto.recordingLog Auto.WithAccount "Race"
      , Auto.unitName "dashboardF1-auto-viernes-2026-10-23" (Auto.Recording Auto.WithAccount "Race")
      , map (\a -> Auto.pieceLabel (Auto.Recording a "Practice 1")) [Auto.WithoutAccount, Auto.WithAccount]
      , Auto.recordingStepLine (atUtc 23 18 30) Auto.WithAccount "Practice 1" (writing False 1 (atUtc 23 18 30)) (Auto.Relaunch 2 Auto.Cut)
      )
        `shouldBe` ( ["grabacion-p1-cuenta.txt", "grabacion-p1-cuenta-2.txt"]
                   , "grabacion-carrera-cuenta.log"
                   , "dashboardF1-auto-viernes-2026-10-23-grabacion-carrera-cuenta"
                   , ["grabación P1, sin cuenta", "grabación P1, con cuenta"]
                   , Just "12:30 (18:30) relanza  grabación P1 con cuenta en grabacion-p1-cuenta-2.txt (se cortó)"
                   )

    it "el grabador: --f1tv solo en la grabación con cuenta, y el tiempo sin mensajes en las dos" $
      map (\a -> Auto.recorderArgs a "/c/g.txt") [Auto.WithoutAccount, Auto.WithAccount]
        `shouldBe` [["/c/g.txt", "7200"], ["--f1tv", "/c/g.txt", "7200"]]

    it "cada minuto: el Finalised de SU sesión manda, después el tope, y uno que salió solo se relanza" $
      let step table alive runs =
            Auto.recordingStep (atUtc 23 18 30) (Just (atUtc 23 23 30)) practice1Slot table (writing alive runs (atUtc 23 18 30))
          p1 st = Just (liveOf "Practice 1" st Heard)
       in [ step (p1 SessionStarted) True 1
          , step (p1 SessionFinalised) True 1
          , step (p1 SessionFinalised) False 3
          , step (Just (liveOf "Qualifying" SessionFinalised Heard)) True 1
          , step Nothing True 1
          , step (p1 SessionStarted) False 1
          ]
            `shouldBe` [ Auto.KeepRecording
                       , Auto.StopRecording Auto.RecFinalised
                       , Auto.StopRecording Auto.RecFinalised
                       , Auto.KeepRecording
                       , Auto.KeepRecording
                       , Auto.Relaunch 2 Auto.Cut
                       ]

    it "el tope para aunque siga grabando; tras cinco relanzamientos, no relanza más" $
      ( Auto.recordingStep (atUtc 23 23 30) (Just (atUtc 23 23 30)) practice1Slot Nothing (writing True 1 (atUtc 23 23 30))
      , map (\runs -> Auto.recordingStep (atUtc 23 18 30) Nothing practice1Slot Nothing (writing False runs (atUtc 23 18 30))) [5, 6]
      )
        `shouldBe` (Auto.StopRecording Auto.RecCapped, [Auto.Relaunch 6 Auto.Cut, Auto.StopRecording Auto.RecGaveUp])

    it "con veces de antes en la carpeta, la grabación sigue en el número siguiente al más alto" $
      ( Auto.recordingsBefore Auto.WithoutAccount "Qualifying" ["resumen.txt", "grabacion-q.log", "grabacion-q-cuenta.txt", "grabacion-p3.txt"]
      , Auto.recordingsBefore Auto.WithoutAccount "Qualifying" ["grabacion-q.txt", "resumen.txt"]
      , Auto.recordingsBefore Auto.WithoutAccount "Qualifying" ["grabacion-q-3.txt", "grabacion-q.txt", "vigia.txt", "grabacion-q.log"]
      , Auto.recordingsBefore Auto.WithAccount "Qualifying" ["grabacion-q.txt", "grabacion-q-cuenta.txt", "grabacion-q-cuenta-2.txt"]
      )
        `shouldBe` (0, 1, 3, 2)

    it "las veces de antes no gastan relanzamientos: con dos en la carpeta, deja de relanzar tras la 8" $
      map (\runs -> Auto.recordingStep (atUtc 23 18 30) Nothing practice1Slot Nothing ((writing False runs (atUtc 23 18 30)) {Auto.rrSkipped = 2})) [6, 7, 8]
        `shouldBe` [Auto.Relaunch 7 Auto.Cut, Auto.Relaunch 8 Auto.Cut, Auto.StopRecording Auto.RecGaveUp]

    it "un fichero que no crece 50 s desde la hora de su sesión: relanza; antes de esa hora, no" $
      let step now = Auto.recordingStep now Nothing practice1Slot Nothing
          snapshot = writing True 1 (atUtc 23 16 46)
       in ( step (atUtc 23 17 53) (writing True 1 (atUtc 23 17 52))
          , step (addUTCTime 49 (atUtc 23 17 52)) (writing True 1 (atUtc 23 17 52))
          , step (addUTCTime 50 (atUtc 23 17 52)) (writing True 1 (atUtc 23 17 52))
          , map (`step` snapshot) [atUtc 23 17 20, addUTCTime 49 (atUtc 23 17 30), atUtc 23 17 31]
          )
            `shouldBe` ( Auto.Relaunch 2 (Auto.Stalled (atUtc 23 17 52))
                       , Auto.KeepRecording
                       , Auto.Relaunch 2 (Auto.Stalled (atUtc 23 17 52))
                       , [Auto.KeepRecording, Auto.KeepRecording, Auto.Relaunch 2 (Auto.Stalled (atUtc 23 16 46))]
                       )

    it "la vez que no conectó (fichero vacío o sin fichero) no cuenta y reusa su número; la que conecta tras intentos lo dice" $
      let step now = Auto.recordingStep now Nothing practice1Slot Nothing
          empty alive runs = (writing alive runs (atUtc 23 17 0)) {Auto.rrFile = Just (0, atUtc 23 17 0), Auto.rrLaunched = atUtc 23 17 0}
       in ( step (atUtc 23 17 1) (empty False 1)
          , step (atUtc 23 18 1) (empty False 6)
          , step (atUtc 23 17 20) (empty True 3)
          , step (atUtc 23 17 40) (empty True 3)
          , step (atUtc 23 17 40) ((writing True 3 (atUtc 23 17 40)) {Auto.rrRetries = 8})
          , step (atUtc 23 17 1) ((writing False 1 (atUtc 23 17 0)) {Auto.rrFile = Nothing})
          )
            `shouldBe` ( Auto.Relaunch 1 Auto.Unconnected
                       , Auto.Relaunch 6 Auto.Unconnected
                       , Auto.KeepRecording
                       , Auto.Relaunch 3 Auto.Unconnected
                       , Auto.Connected
                       , Auto.Relaunch 1 Auto.Unconnected
                       )

    it "lo que escribe al relanzar porque no crece, al no conectar (solo la primera vez) y al conectar" $
      let t = atUtc 23 17 55
          line = Auto.recordingStepLine t Auto.WithoutAccount "Practice 1"
          retried n = (writing True 3 t) {Auto.rrRetries = n}
       in [ line (writing True 1 (atUtc 23 17 52)) (Auto.Relaunch 2 (Auto.Stalled (atUtc 23 17 52)))
          , line (retried 0) (Auto.Relaunch 3 Auto.Unconnected)
          , line (retried 2) (Auto.Relaunch 3 Auto.Unconnected)
          , line (retried 8) Auto.Connected
          , line (retried 1) Auto.Connected
          , line (retried 0) Auto.KeepRecording
          ]
            `shouldBe` [ Just "11:55 (17:55) relanza  grabación P1 en grabacion-p1-2.txt (no crece desde las 11:52)"
                       , Just "11:55 (17:55) relanza  grabación P1 en grabacion-p1-3.txt (sin conectar; reintenta cada minuto sin contar)"
                       , Nothing
                       , Just "11:55 (17:55) conecta  grabación P1 en grabacion-p1-3.txt (tras 8 intentos)"
                       , Just "11:55 (17:55) conecta  grabación P1 en grabacion-p1-3.txt (tras 1 intento)"
                       , Nothing
                       ]

    it "lo que escribe en resumen.txt" $
      let t = atUtc 23 17 40
       in ( Auto.recordingStepLine t Auto.WithoutAccount "Practice 1" (writing False 1 t) (Auto.Relaunch 2 Auto.Cut)
          , map (Auto.recordingStopLine t Auto.WithoutAccount "Practice 1" 6)
              [Auto.RecFinalised, Auto.RecCapped, Auto.RecCancelled, Auto.RecGaveUp]
          , Auto.instanceChange t (Auto.recordingName Auto.WithoutAccount "Practice 1") (Just 3000) Nothing
          )
            `shouldBe` ( Just "11:40 (17:40) relanza  grabación P1 en grabacion-p1-2.txt (se cortó)"
                       , [ "11:40 (17:40) para     grabación P1 (Finalised)"
                         , "11:40 (17:40) para     grabación P1 (tope)"
                         , "11:40 (17:40) para     grabación P1 (cancelada)"
                         , "11:40 (17:40) deja     grabación P1 (se cortó 6 veces; no relanza más)"
                         ]
                       , Just "11:40 (17:40) pierde   grabación P1: no contesta ninguna instancia"
                       )

  describe "Common.Account: la hora local del aviso" $ do
    it "con la zona del navegador (minutos detrás de UTC), también al cambiar de día, de mes, de año o en un 29 de febrero" $
      [ localStamp 360 "2026-11-07T23:06:58Z"
      , localStamp 360 "2026-11-01T03:00:00Z"
      , localStamp (-60) "2026-12-31T23:30:00Z"
      , localStamp 360 "2028-03-01T02:00:00Z"
      , localStamp 0 " 2026-11-04T09:05:00Z "
      ]
        `shouldBe` [ Just (Stamp "sáb" 7 "17:06")
                   , Just (Stamp "sáb" 31 "21:00")
                   , Just (Stamp "vie" 1 "00:30")
                   , Just (Stamp "mar" 29 "20:00")
                   , Just (Stamp "mié" 4 "09:05")
                   ]

    it "lo que no tiene la forma que emite el backend, nada" $
      map (localStamp 360) ["", "2026-11-07", "2026-11-07T23:06:58", "2026-13-07T23:06:58Z", "2026-11-07T25:06:58Z", "2026-11-07 23:06:58Z"]
        `shouldBe` replicate 6 Nothing

  describe "Common.Account: la línea del pie" $ do
    let valid   = F1TVValid "2026-11-07T23:06:58Z"
        expired = F1TVExpired "2026-11-07T23:06:58Z"
    it "si vale, siempre, en directo o no" $
      [accountFoot 360 False (Just valid), accountFoot 360 True (Just valid)]
        `shouldBe` replicate 2 (Just (FootQuiet "F1TV: vale hasta sáb 7, 17:06"))

    it "si no vale, en ámbar solo en el directo: fuera de él lo dice el aviso" $
      [ accountFoot 360 True (Just expired)
      , accountFoot 360 True (Just F1TVMissing)
      , accountFoot 360 True (Just F1TVUnreadable)
      , accountFoot 360 False (Just expired)
      , accountFoot 360 False (Just F1TVMissing)
      ]
        `shouldBe` [ Just (FootWarn "F1TV: caducó sáb 7, 17:06")
                   , Just (FootWarn "F1TV: no hay cuenta")
                   , Just (FootWarn "F1TV: no se entiende el fichero de la cuenta")
                   , Nothing
                   , Nothing
                   ]

    it "sin saber de la cuenta, nada; con una hora rara, sin hora" $
      [ accountFoot 360 False Nothing
      , accountFoot 360 True Nothing
      , accountFoot 360 False (Just (F1TVValid "ayer"))
      , accountFoot 360 True (Just (F1TVExpired "ayer"))
      ]
        `shouldBe` [Nothing, Nothing, Just (FootQuiet "F1TV: vale hasta"), Just (FootWarn "F1TV: caducó")]

  describe "Common.Account: el aviso encima de la gráfica" $ do
    let valid   = F1TVValid "2026-11-07T23:06:58Z"
        expired = F1TVExpired "2026-11-07T23:06:58Z"
        at      = Just "2026-11-07T20:15:00Z"
    it "si la cuenta no vale, su estado y lo que se enseña, con el comando" $
      [ accountNotice 360 False (Just expired) (Just Sample) Nothing
      , accountNotice 360 False (Just F1TVMissing) (Just Cached) at
      , accountNotice 360 False (Just F1TVMissing) (Just Cached) Nothing
      , accountNotice 360 False (Just F1TVUnreadable) (Just Fresh) Nothing
      , accountNotice 360 False (Just expired) Nothing Nothing
      ]
        `shouldBe` [ Just (Notice "La cuenta de F1TV caducó el sáb 7 a las 17:06: las sesiones acabadas salen de ejemplo." True)
                   , Just (Notice "No hay cuenta de F1TV: es lo guardado de las 14:15." True)
                   , Just (Notice "No hay cuenta de F1TV: es lo guardado." True)
                   , Just (Notice "No se entiende el fichero de la cuenta de F1TV." True)
                   , Just (Notice "La cuenta de F1TV caducó el sáb 7 a las 17:06." True)
                   ]

    it "si vale o no se sabe, el aviso de la procedencia, sin comando; con lo fresco, nada" $
      [ accountNotice 360 False (Just valid) (Just Sample) Nothing
      , accountNotice 360 False (Just valid) (Just Cached) at
      , accountNotice 360 False Nothing (Just Sample) Nothing
      , accountNotice 360 False (Just valid) (Just Fresh) Nothing
      , accountNotice 360 False Nothing Nothing Nothing
      ]
        `shouldBe` [ Just (Notice "Datos de ejemplo: la fuente nunca ha respondido" False)
                   , Just (Notice "Dato guardado: la fuente no responde ahora mismo (14:15)" False)
                   , Just (Notice "Datos de ejemplo: la fuente nunca ha respondido" False)
                   , Nothing
                   , Nothing
                   ]

    it "en el directo, ninguno: la gráfica es del feed" $
      [ accountNotice 360 True (Just expired) (Just Sample) Nothing
      , accountNotice 360 True (Just valid) (Just Cached) at
      , accountNotice 360 True Nothing (Just Sample) Nothing
      ]
        `shouldBe` replicate 3 Nothing

  describe "Common.Account: el aviso cuando nadie tiene vuelta (2026-11-25 (k))" $ do
    let valid   = F1TVValid "2026-11-07T23:06:58Z"
        expired = F1TVExpired "2026-11-07T23:06:58Z"
    it "con la cuenta que no vale, su estado como causa, con el comando" $
      [ noLapsNotice 360 False (Just expired)
      , noLapsNotice 360 False (Just F1TVMissing)
      , noLapsNotice 360 False (Just F1TVUnreadable)
      ]
        `shouldBe` [ Just (Notice "La cuenta de F1TV caducó el sáb 7 a las 17:06: sin ella no llegan las vueltas de las sesiones acabadas." True)
                   , Just (Notice "No hay cuenta de F1TV: sin ella no llegan las vueltas de las sesiones acabadas." True)
                   , Just (Notice "No se entiende el fichero de la cuenta de F1TV: sin él no llegan las vueltas de las sesiones acabadas." True)
                   ]

    it "con la cuenta que vale, sin saber de ella o en el directo, ninguno" $
      [ noLapsNotice 360 False (Just valid)
      , noLapsNotice 360 False Nothing
      , noLapsNotice 360 True (Just expired)
      , noLapsNotice 360 True (Just F1TVMissing)
      ]
        `shouldBe` replicate 4 Nothing

  describe "Common.Account: el aviso de la telemetría incompleta" $ do
    let valid   = F1TVValid "2026-11-07T23:06:58Z"
        expired = F1TVExpired "2026-11-07T23:06:58Z"
        at      = Just "2026-11-07T20:15:00Z"
        gap c   = Just (MkTelemetryGap c "2026-11-07T00:40:05Z")
    it "sin ella, el mismo aviso que accountNotice" $ do
      let cases = [ (l, a, o, f) | l <- [False, True]
                                 , a <- [Nothing, Just valid, Just expired, Just F1TVMissing]
                                 , o <- [Nothing, Just Fresh, Just Cached, Just Sample]
                                 , f <- [Nothing, at] ]
      [cardNotice 360 l a o f Nothing | (l, a, o, f) <- cases]
        `shouldBe` [accountNotice 360 l a o f | (l, a, o, f) <- cases]

    it "cuánto cubre y a qué hora se vuelve a pedir; con 0 %, que no hay; sin hora que se lea, sin ella" $
      [ cardNotice 360 False (Just valid) (Just Fresh) Nothing (gap 0.0421)
      , cardNotice 360 False Nothing Nothing Nothing (gap 0.003)
      , cardNotice 360 False (Just valid) (Just Fresh) Nothing (Just (MkTelemetryGap 0.2 "luego"))
      ]
        `shouldBe` [ Just (Notice "Telemetría incompleta: cubre el 4 % de las vueltas. Se vuelve a pedir a las 18:40." False)
                   , Just (Notice "No hay telemetría de las vueltas. Se vuelve a pedir a las 18:40." False)
                   , Just (Notice "Telemetría incompleta: cubre el 20 % de las vueltas. Se vuelve a pedir." False)
                   ]

    it "con lo guardado, las dos frases juntas; con la cuenta que no vale, solo la suya; en el directo, ninguno" $
      [ cardNotice 360 False (Just valid) (Just Cached) at (gap 0.0421)
      , cardNotice 360 False (Just expired) (Just Sample) Nothing (gap 0.0421)
      , cardNotice 360 True (Just valid) (Just Fresh) Nothing (gap 0.0421)
      ]
        `shouldBe` [ Just (Notice "Dato guardado: la fuente no responde ahora mismo (14:15). Telemetría incompleta: cubre el 4 % de las vueltas. Se vuelve a pedir a las 18:40." False)
                   , Just (Notice "La cuenta de F1TV caducó el sáb 7 a las 17:06: las sesiones acabadas salen de ejemplo." True)
                   , Nothing
                   ]

    it "el archivo cortado: con cuántas tuvo, la vuelta en que acaba; sin saberlo, o sin más, sin números" $
      map cutSentence [MkArchiveCut 56 (Just 71), MkArchiveCut 23 Nothing, MkArchiveCut 71 (Just 71)]
        `shouldBe` [ "El archivo de F1 de esta carrera acaba en la vuelta 56 de 71: la más rápida es la de esas 56."
                   , "El archivo de F1 de esta sesión está cortado: la más rápida es la de lo que trae."
                   , "El archivo de F1 de esta sesión está cortado: la más rápida es la de lo que trae."
                   ]

    it "la línea del archivo cortado, fuera del directo y aunque la cuenta no valga; entera o en el directo, ninguna" $
      [ cutNotice False (Just (MkArchiveCut 56 (Just 71)))
      , cutNotice False Nothing
      , cutNotice True (Just (MkArchiveCut 56 (Just 71)))
      ]
        `shouldBe` [Just (cutSentence (MkArchiveCut 56 (Just 71))), Nothing, Nothing]

    it "toca volver a pedirla el primer minuto después de su hora; con una hora que no se lee, nunca" $ do
      -- 2026-11-07T00:40:05Z es el minuto 29 900 200 desde 1970 (date -u +%s, entre 60).
      let g = MkTelemetryGap 0.04 "2026-11-07T00:40:05Z"
      map (`retryDue` g) [29900199 .. 29900202] `shouldBe` [False, False, True, True]
      retryDue maxBound (MkTelemetryGap 0.04 "luego") `shouldBe` False

  describe "Handler.FastF1.Helper.sessionTimeout" $
    it "latest, el configurado; una sesión elegida, 30 s o el configurado si es mayor" $ do
      FastF1.sessionTimeout 5 "latest" `shouldBe` 5
      FastF1.sessionTimeout 5 "2026-21-R" `shouldBe` FastF1.chosenSessionTimeout
      FastF1.chosenSessionTimeout `shouldBe` 30
      FastF1.sessionTimeout 60 "2026-21-R" `shouldBe` 60

  -- Un microservicio que acepta la conexión y no contesta, como el colgado: con el techo de
  -- la configuración a 1 s, los stints de la última sesión fallan antes de 3 s; los de una
  -- sesión elegida, de control, siguen esperando a los 3 s (su techo es de 30). Solo se atrapa
  -- 'HttpException': un @try@ más ancho se tragaría el corte del propio 'timeout'.
  describe "Handler.Live.Manager: el techo de los stints de la última sesión" $ do
    let stints fetch = silentService $ \cfg ->
          timeout 3000000 (try (fetch cfg "2026-20-R") :: IO (Either HttpException FastF1Stints))
    it "los de la última sesión, con el techo de la configuración" $
      (fmap isLeft <$> stints LiveManager.fetchLatestStints) `shouldReturn` Just True
    it "control: los de una sesión elegida siguen esperando" $
      (fmap isLeft <$> stints LiveManager.fetchFastF1Stints) `shouldReturn` Nothing

  describe "Handler.FastF1: el estado de la cuenta para la página" $ do
    it "vale, caducó (también justo ahora, como en Auto), no hay o no se entiende" $
      let now = atUtc 23 16 0
       in map (FastF1.accountFrom now)
            [ FastF1.TokenExpires (atUtc 25 18 40)
            , FastF1.TokenExpires now
            , FastF1.TokenExpires (atUtc 13 15 40)
            , FastF1.TokenMissing
            , FastF1.TokenUnreadable
            ]
            `shouldBe` [ F1TVValid "2026-10-25T18:40:00Z"
                       , F1TVExpired "2026-10-23T16:00:00Z"
                       , F1TVExpired "2026-10-13T15:40:00Z"
                       , F1TVMissing
                       , F1TVUnreadable
                       ]

    it "del fichero solo sale la hora: nada de value llega a la página" $
      let shown = LBS.toStrict (encode (FastF1.accountFrom (atUtc 23 16 0) (FastF1.tokenFile fakeToken)))
       in filter (\p -> BC.pack (T.unpack p) `BC.isInfixOf` shown) (fakeTokenParts <> ["Nadie"])
            `shouldBe` []

    it "viaja como estado y hora; sin hora, la hora no va" $
      map encode [F1TVValid "2026-11-07T23:06:58Z", F1TVExpired "2026-11-07T23:06:58Z", F1TVMissing, F1TVUnreadable]
        `shouldBe` [ "{\"state\":\"valid\",\"until\":\"2026-11-07T23:06:58Z\"}"
                   , "{\"state\":\"expired\",\"until\":\"2026-11-07T23:06:58Z\"}"
                   , "{\"state\":\"missing\"}"
                   , "{\"state\":\"unreadable\"}"
                   ]

    it "lo que la página decodifica es lo que el backend codificó" $
      let states = [F1TVValid "2026-11-07T23:06:58Z", F1TVExpired "2026-11-07T23:06:58Z", F1TVMissing, F1TVUnreadable]
       in map (eitherDecode . encode) states `shouldBe` map Right states

    it "un estado que no se conoce, o valid sin hora, no decodifica" $
      map (\s -> isLeft (eitherDecode s :: Either String F1TVAccount))
        ["{\"state\":\"renewing\"}", "{\"state\":\"valid\"}"]
        `shouldBe` [True, True]

    it "la ruta es /api/f1tv" $
      f1tvPath `shouldBe` "/api/f1tv"

  describe "Auto: las comprobaciones" $ do
    it "OpenF1 con su código, o «sin respuesta»" $
      map Auto.openf1Check [Just 200, Just 401, Nothing]
        `shouldBe` [(Auto.Ok, "200"), (Auto.Aviso, "401"), (Auto.Falla, "sin respuesta")]

    it "del token solo se lee la caducidad; un fichero vacío o que no es un token, nada" $
      map FastF1.tokenExpiry [fakeToken, fakeToken <> "\n", "", "no-es-un-token"]
        `shouldBe` [Just (atUtc 25 18 40), Just (atUtc 25 18 40), Nothing, Nothing]

    it "la caducidad es la de expires_at menos el margen de FastF1, también con fracción" $
      map FastF1.tokenExpiry [tokenJson 1 "1792953900.0", tokenJson 1 "1792953900.5", tokenJson 1 "1792953900"]
        `shouldBe` [ Just (atUtc 25 18 40)
                   , Just (addUTCTime 0.5 (atUtc 25 18 40))
                   , Just (atUtc 25 18 40)
                   ]

    it "otra versión del fichero, el JWT crudo de antes o un JSON sin expires_at, nada" $
      map FastF1.tokenExpiry [tokenJson 2 "1792953900.0", fakeJwt, "{\"version\": 1, \"value\": \"x\"}"]
        `shouldBe` [Nothing, Nothing, Nothing]

    it "los dos umbrales del token y lo que dice cada uno" $
      let check = Auto.tokenCheck (atUtc 23 16 0) (atUtc 23 22 0) (Just (atUtc 25 22 0)) . FastF1.TokenExpires
       in map check [atUtc 26 16 40, atUtc 25 18 40, atUtc 23 19 10, atUtc 13 15 40]
            `shouldBe` [ (Auto.Ok, "vale hasta lun 26 10:40 (16:40)")
                       , (Auto.Aviso, "vale hoy; caduca el dom 25 12:40 (18:40), antes del fin del GP")
                       , (Auto.Falla, "caduca a las 13:10 (19:10), antes del fin de hoy")
                       , (Auto.Falla, "caducó el mar 13 09:40 (15:40)")
                       ]

    it "sin token, FALLA; sin calendario, lo dice" $
      let check = Auto.tokenCheck (atUtc 23 16 0) (atUtc 23 22 0) (Just (atUtc 25 22 0))
       in ( check FastF1.TokenMissing
          , check FastF1.TokenUnreadable
          , Auto.tokenCheck (atUtc 23 16 0) (atUtc 23 21 0) Nothing (FastF1.TokenExpires (atUtc 26 16 40))
          )
            `shouldBe` ( (Auto.Falla, "no hay token (no existe ~/.local/share/fastf1/f1auth_token.json)")
                       , (Auto.Falla, "no hay token (no se entiende f1auth_token.json)")
                       , (Auto.Ok, "vale hasta lun 26 10:40 (16:40); sin calendario: comparado con el inicio de la última sesión de hoy")
                       )

    it "la línea del token no lleva nada del token" $
      let now = atUtc 23 16 0
          (verdict, detail) = Auto.tokenCheck now (atUtc 23 22 0) (Just (atUtc 25 22 0)) (FastF1.tokenFile fakeToken)
          line = Auto.checkLine now verdict "token F1TV" detail
       in filter (`T.isInfixOf` line) (fakeTokenParts <> ["Nadie"]) `shouldBe` []

    it "hasta cuándo tiene que valer: hoy y su gran premio; sin calendario, el inicio de la última de hoy" $
      let us name s e = CalendarEntry name "United States Grand Prix" s e
          calendar =
            [ us "Practice 1" (atUtc 23 17 30) (atUtc 23 18 30)
            , us "Practice 2" (atUtc 23 21 0) (atUtc 23 22 0)
            , us "Race" (atUtc 25 20 0) (atUtc 25 22 0)
            , CalendarEntry "Race" "Siguiente Grand Prix" (atUtc 30 20 0) (atUtc 30 22 0)
            ]
       in ( Auto.tokenNeed calendar austinFriday austinSlots
          , Auto.tokenNeed [] austinFriday austinSlots
          , Auto.tokenNeed [CalendarEntry "Practice 1" "" (atUtc 23 17 30) (atUtc 23 18 30)] austinFriday austinSlots
          , Auto.tokenNeed [] austinFriday []
          )
            `shouldBe` ( Just (atUtc 23 22 0, Just (atUtc 25 22 0))
                       , Just (atUtc 23 21 0, Nothing)
                       , Just (atUtc 23 18 30, Just (atUtc 23 18 30))
                       , Nothing
                       )

    it "el gran premio es el del mismo año: el de 2027, con el mismo nombre, no cuenta" $
      let us name s e = CalendarEntry name "United States Grand Prix" s e
          in2027 d h = UTCTime (fromGregorian 2027 10 d) (fromInteger (h * 3600))
          calendar =
            [ us "Practice 1" (atUtc 23 17 30) (atUtc 23 18 30)
            , us "Race" (atUtc 25 20 0) (atUtc 25 22 0)
            , us "Practice 1" (in2027 22 17) (in2027 22 18)
            , us "Race" (in2027 24 20) (in2027 24 22)
            ]
       in Auto.tokenNeed calendar austinFriday austinSlots `shouldBe` Just (atUtc 23 18 30, Just (atUtc 25 22 0))

    it "la página: los tres códigos y la sesión; si contesta la otra, AVISO; si ninguna, FALLA" $
      let page p = Auto.PageReply p 200 (Just "text/html; charset=utf-8") (Just 200) (Just (200, encode (liveOf "Race" SessionFinalised Derived)))
       in [ Auto.pageCheck [3000, 3001] (Just (page 3000))
          , Auto.pageCheck [3000, 3001] (Just (page 3001))
          , Auto.pageCheck [3000, 3001] Nothing
          ]
            `shouldBe` [ (Auto.Ok, "/ 200 · all.js 200 · /api/live 200 (Race)")
                       , (Auto.Aviso, "clon en :3001; master no contesta · / 200 · all.js 200 · /api/live 200 (Race)")
                       , (Auto.Falla, "no contesta master en :3000 ni clon en :3001")
                       ]

    it "cualquier petición que no da lo esperado es FALLA; sin sesión, OK" $
      let base = Auto.PageReply 3000 200 (Just "text/html") (Just 200) (Just (200, encode (liveOf "Race" SessionFinalised Derived)))
       in map (Auto.pageCheck [3000, 3001] . Just)
            [ base {Auto.pgScript = Just 404}
            , base {Auto.pgLive = Just (200, "<html>")}
            , base {Auto.pgLive = Just (200, encode (LiveTable Nothing [] [] NextUnknown Nothing))}
            , base {Auto.pgIndexType = Just "application/json"}
            , base {Auto.pgLive = Nothing}
            ]
            `shouldBe` [ (Auto.Falla, "/ 200 · all.js 404 · /api/live 200 (Race)")
                       , (Auto.Falla, "/ 200 · all.js 200 · /api/live 200 sin entender")
                       , (Auto.Ok, "/ 200 · all.js 200 · /api/live 200 (sin sesión)")
                       , (Auto.Falla, "/ 200 sin HTML · all.js 200 · /api/live 200 (Race)")
                       , (Auto.Falla, "/ 200 · all.js 200 · /api/live sin respuesta")
                       ]

    it "el log: sin --log, AVISO; un fichero que no existe, FALLA; si existe, desde el último arranque" $
      map Auto.logVerdict [Nothing, Just ("/home/x/dev.txt", Nothing), Just ("/home/x/dev.txt", Just gpLogLines)]
        `shouldBe` [ (Auto.Aviso, "sin --log: no se mira")
                   , (Auto.Falla, "no existe /home/x/dev.txt")
                   , (Auto.Aviso, "0 con «error», 1 de OpenF1 429, 6 de cortes del feed")
                   ]

    it "lo que escribe una tanda: su línea en comprobaciones.txt y la cuenta en resumen.txt" $
      ( Auto.checkLine (addUTCTime 1 (atUtc 23 16 0)) Auto.Aviso "token F1TV"
          "vale hoy; caduca el dom 25 12:40 (18:40), antes del fin del GP"
      , Auto.checksSummary (atUtc 23 16 0) "comprobaciones de arranque"
          [("OpenF1", Auto.Ok), ("token F1TV", Auto.Ok), ("página", Auto.Ok), ("log", Auto.Ok)]
      , Auto.checksSummary (atUtc 23 16 45) "comprobaciones antes de la P1"
          [("OpenF1", Auto.Ok), ("token F1TV", Auto.Ok), ("página", Auto.Falla), ("log", Auto.Aviso)]
      )
        `shouldBe` ( "10:00:01 (16:00:01) AVISO  token F1TV  vale hoy; caduca el dom 25 12:40 (18:40), antes del fin del GP"
                   , "10:00 (16:00) acaba    comprobaciones de arranque: 4 OK"
                   , "10:45 (16:45) acaba    comprobaciones antes de la P1: 2 OK, 1 AVISO (log), 1 FALLA (página)"
                   )

    it "una tanda cancelada a mitad dice que la cancelaron, como el vigía y la grabación" $
      Auto.checksStopLine (atUtc 23 17 6) "comprobaciones de arranque"
        `shouldBe` "11:06 (17:06) para     comprobaciones de arranque (canceladas)"

    it "la orden de una tanda lleva el log y hasta cuándo el token; las demás piezas no (ida y vuelta)" $
      let plan = Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots
          need = Just (atUtc 23 22 0, Just (atUtc 25 22 0))
          orders =
            map (\p -> Auto.withChecks (Just "/home/x/dev.txt") need p (Auto.dispatchFor storeTools 3000 austinSlots plan p)) plan
       in ( map Auto.dispatchArgs (take 1 orders)
          , map Auto.diLog orders
          , map (Auto.parseDispara . Auto.dispatchArgs) orders == map Right orders
          )
            `shouldBe` ( [ [ "--puerto", "3000", "--log", "/home/x/dev.txt"
                           , "--fin-hoy", "2026-10-23T22:00:00Z", "--fin-gp", "2026-10-25T22:00:00Z"
                           , "--diario", "2026-10-23T16:00:00Z", "2026-10-24T03:00:00Z" ] ]
                       , [ Just "/home/x/dev.txt", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just "/home/x/dev.txt"
                         , Nothing, Nothing, Just "/home/x/dev.txt" ]
                       , True
                       )

  describe "Auto: el observador" $ do
    it "lee la respuesta real del lector: la orden salió, 22 filas, el Live y cuatro problemas" $
      fmap
        (\a -> (Auto.raOk a, Auto.prRows <$> Auto.raReading a, Auto.prLive <$> Auto.raReading a, length . Auto.prProblems <$> Auto.raReading a))
        (Auto.readerAnswer (TE.encodeUtf8 readerCaida))
        `shouldBe` Just (True, Just 22, Just True, Just 4)

    it "una respuesta que no se entiende no se adivina; una orden fallida trae su error" $
      ( Auto.readerAnswer "no es json"
      , Auto.raError <$> Auto.readerAnswer (TE.encodeUtf8 "{\"orden\":\"lee\",\"ok\":false,\"ms\":0,\"error\":\"no hay página abierta\"}")
      )
        `shouldBe` (Nothing, Just (Just "no hay página abierta"))

    it "la línea de un minuto: la banda partida, Live y la última frontera, y la captura" $
      Auto.observerLine (atUtc 19 22 33) (Auto.PageRead vivoReading (Just "223300.png"))
        `shouldBe` "observador 16:33 (22:33): banda «Singapore Grand Prix · Singapore · Race · En marcha · United States Grand Prix · en 9 d 23 h 33 min» · Live Timing 22 filas · Lap Comparison Live, más rápida, S3 −0.999 s · sin problemas · captura 223300.png"

    it "con el aviso de Lap Comparison, el aviso en vez de la vuelta" $
      Auto.observerLine (atUtc 19 22 34) (Auto.PageRead acabadaReading Nothing)
        `shouldBe` "observador 16:34 (22:34): banda «Singapore Grand Prix · Singapore · Race · Finalizada · United States Grand Prix · en 9 d 23 h 32 min» · Live Timing 22 filas · Lap Comparison sin Live, aviso «Sesión acabada: lo último del directo» · sin problemas"

    it "de los problemas, cuántos y el primero, sin el origen de la instancia (lectura real)" $
      fmap (Auto.observerLine (atUtc 19 22 35) . (`Auto.PageRead` Nothing))
        (Auto.raReading =<< Auto.readerAnswer (TE.encodeUtf8 readerCaida))
        `shouldSatisfy` maybe False (" · 4 problemas («falló GET /api/live: net::ERR_EMPTY_RESPONSE», …)" `T.isSuffixOf`)

    it "las demás líneas de observador.txt" $
      [ Auto.observerLine (atUtc 23 18 0) (Auto.PageClosed (atUtc 23 18 15))
      , Auto.observerLine (atUtc 19 23 12) (Auto.PausedWithoutPage (atUtc 19 23 25))
      , Auto.observerLine (atUtc 23 18 15) (Auto.PageOpened 3000 627)
      , Auto.observerLine (atUtc 23 18 32) (Auto.PageNotOpened 3000 "page.goto: Timeout 15000ms exceeded.\nCall log: …")
      , Auto.observerLine (atUtc 23 17 2) Auto.NoInstance
      , Auto.observerLine (atUtc 23 19 2) Auto.ReaderHung
      ]
        `shouldBe` [ "observador 12:00 (18:00): cierra la página (foto del reloj de la P1, hasta las 12:15)"
                   , "observador 17:12 (23:12): en pausa (foto del reloj de la P1, hasta las 17:25)"
                   , "observador 12:15 (18:15): abre la página en :3000 (0,6 s)"
                   , "observador 12:32 (18:32): no carga la página (:3000 sin respuesta en 15 s)"
                   , "observador 11:02 (17:02): no carga la página (no contesta ninguna instancia)"
                   , "observador 13:02 (19:02): el lector no contestó en 30 s; se relanza"
                   ]

    it "sus líneas de resumen.txt" $
      [ Auto.pauseLine (atUtc 23 18 0) (atUtc 23 18 15)
      , Auto.reopenLine (atUtc 23 18 15) 3000
      , Auto.readerRelaunchLine (atUtc 23 19 2)
      , Auto.observerStopLine (atUtc 24 3 6) Auto.ObserverVigiaGone
      , Auto.observerStopLine (atUtc 24 3 0) Auto.ObserverCapped
      , Auto.observerStopLine (atUtc 23 17 6) Auto.ObserverCancelled
      ]
        `shouldBe` [ "12:00 (18:00) cierra   observador (foto del reloj de la P1, hasta 12:15 (18:15))"
                   , "12:15 (18:15) abre     observador en master en :3000"
                   , "13:02 (19:02) relanza  observador (el lector no contestó en 30 s)"
                   , "21:06 (03:06) para     observador (paró el vigía)"
                   , "21:00 (03:00) para     observador (tope)"
                   , "11:06 (17:06) para     observador (cancelado)"
                   ]

    it "una captura cada cinco minutos, desde el primero" $
      filter Auto.captureDue [0 .. 11] `shouldBe` [0, 5, 10]

    it "para con el vigía desde su segundo minuto, y no si systemd no contestó" $
      map (uncurry Auto.vigiaGone) [(0, Just False), (1, Just False), (1, Nothing), (3, Just True)]
        `shouldBe` [False, True, False, False]

    it "abre la página sin diferido" $
      Auto.pageUrl 3001 `shouldBe` "http://127.0.0.1:3001/?retraso=0"

    it "su fila en la tabla, con la pausa y el tope" $
      any ("observador                        ahora            cuando para el vigía · pausa 12:00–12:15 (18:00–18:15) · tope 21:00 (03:00)" `T.isInfixOf`)
        (Auto.dayTable (atUtc 23 16 0) Nothing (Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots))
        `shouldBe` True

    it "en la vista, su última línea bajo la del vigía y la del vigía manual, tal cual" $
      ( drop 3 (Auto.viewLines "cabecera" [] [] [] Nothing (Just manualLine) (Just "observador 12:38 (18:38): banda «…»"))
      , drop 3 (Auto.viewLines "cabecera" [] [] [] Nothing Nothing Nothing)
      )
        `shouldBe` ( [ "vigía: todavía sin líneas", "vigía manual: " <> manualLine
                     , "observador 12:38 (18:38): banda «…»", "Ctrl+C sale; lo programado sigue" ]
                   , [ "vigía: todavía sin líneas", "vigía manual: todavía sin líneas"
                     , "observador: todavía sin líneas", "Ctrl+C sale; lo programado sigue" ]
                   )

  describe "Auto: la memoria y el vigía manual" $ do
    let cap = Just (atUtc 24 3 0)
        t = atUtc 23 20 0

    it "la memoria para cuando para el vigía; el vigía manual, solo con su tope; los dos, si su guion se cae" $
      [ Auto.scriptStep Auto.Memory t cap 2 (Just False) True
      , Auto.scriptStep Auto.ManualVigia t cap 2 (Just False) True
      , Auto.scriptStep Auto.Memory t cap 0 (Just False) True        -- el primer minuto, aún no
      , Auto.scriptStep Auto.Memory t cap 2 Nothing True             -- systemd no contestó
      , Auto.scriptStep Auto.Memory t cap 2 (Just True) True
      , Auto.scriptStep Auto.ManualVigia (atUtc 24 3 0) cap 2 (Just True) True
      , Auto.scriptStep Auto.Memory (atUtc 24 3 0) cap 2 (Just False) True  -- el tope va antes
      , Auto.scriptStep Auto.ManualVigia t cap 2 (Just True) False
      ]
        `shouldBe` [ Just Auto.ScriptVigiaGone, Nothing, Nothing, Nothing, Nothing
                   , Just Auto.ScriptCapped, Just Auto.ScriptCapped, Just Auto.ScriptExited ]

    it "su línea al parar, con el motivo" $
      [ Auto.scriptStopLine (atUtc 23 20 35) "memoria" Auto.ScriptVigiaGone
      , Auto.scriptStopLine (atUtc 24 3 0) "vigía manual" Auto.ScriptCapped
      , Auto.scriptStopLine (atUtc 23 20 35) "vigía manual" Auto.ScriptExited
      , Auto.scriptStopLine (atUtc 23 20 35) "memoria" Auto.ScriptCancelled
      ]
        `shouldBe` [ "14:35 (20:35) para     memoria (paró el vigía)"
                   , "21:00 (03:00) para     vigía manual (tope)"
                   , "14:35 (20:35) para     vigía manual (salió solo)"
                   , "14:35 (20:35) para     memoria (cancelado)"
                   ]

    it "sus ficheros van en la carpeta del día; las demás piezas no lanzan guion" $
      ( Auto.scriptArgs Auto.ManualVigia 3001 "/m/d"
      , Auto.scriptArgs Auto.Memory 3001 "/m/d"
      , Auto.scriptArgs Auto.Vigia 3001 "/m/d"
      , map Auto.scriptLog [Auto.Memory, Auto.ManualVigia]
      )
        `shouldBe` ( ["3001", "/m/d/vigia-manual.txt", "/m/d/vigia-manual"]
                   , ["/m/d/memoria.tsv"]
                   , []
                   , ["memoria.log", "vigia-manual.log"]
                   )

    it "sus filas en la tabla, con el tope del día" $
      let table = Auto.dayTable (atUtc 23 16 0) Nothing (Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots)
          row label stops = "  " <> T.justifyLeft 34 ' ' label <> T.justifyLeft 17 ' ' "ahora" <> stops
       in map (`elem` table)
            [ row "memoria" "cuando para el vigía · tope 21:00 (03:00)"
            , row "vigía manual" "arranca 30 s tras el vigía; para solo con el tope · tope 21:00 (03:00)"
            ]
            `shouldBe` [True, True]

    it "su unidad no se confunde con la del vigía: lo pendiente y la carpeta" $
      let folder = "dashboardF1-auto-viernes-2026-11-20"
          fri = fromGregorian 2026 11 20
       in ( Auto.pendingKeys [(fri, folder)]
              [ Auto.TimerRow (T.pack folder <> "-vigia.timer") (Just 1)
              , Auto.TimerRow (T.pack folder <> "-vigia-manual.timer") (Just 1)
              , Auto.TimerRow (T.pack folder <> "-memoria.timer") (Just 1)
              ]
          , Auto.foldersWithUnits [folder] [T.pack folder <> "-vigia-manual.service"]
          )
            `shouldBe` ([(fri, "vigia"), (fri, "vigia-manual"), (fri, "memoria")], [folder])

  describe "Auto: los nombres" $ do
    it "las sesiones del feed, cortas en unidades y ficheros y legibles en pantalla" $
      map (\n -> (Auto.sessionShort n, Auto.sessionLabel n))
          ["Practice 1", "Qualifying", "Sprint Qualifying", "Sprint", "Race", "Day 1"]
        `shouldBe` [ ("p1", "P1"), ("q", "Q"), ("sq", "SQ"), ("sprint", "Sprint")
                   , ("carrera", "carrera"), ("day-1", "day-1") ]

    it "cada pieza tiene su unidad: la carpeta y la pieza" $
      map (Auto.unitName "dashboardF1-auto-viernes-2026-10-23")
          [ Auto.Checks Nothing, Auto.Checks (Just "Practice 1"), Auto.Vigia, Auto.Observer Nothing, Auto.Memory
          , Auto.ManualVigia, Auto.Recording Auto.WithoutAccount "Race" ]
        `shouldBe` [ "dashboardF1-auto-viernes-2026-10-23-comprobaciones-inicio"
                   , "dashboardF1-auto-viernes-2026-10-23-comprobaciones-p1"
                   , "dashboardF1-auto-viernes-2026-10-23-vigia"
                   , "dashboardF1-auto-viernes-2026-10-23-observador"
                   , "dashboardF1-auto-viernes-2026-10-23-memoria"
                   , "dashboardF1-auto-viernes-2026-10-23-vigia-manual"
                   , "dashboardF1-auto-viernes-2026-10-23-grabacion-carrera"
                   ]

    it "relanzar el mismo día abre la primera carpeta libre: -2, -3…" $
      map (Auto.nextFolder "d") [[], ["otra"], ["d"], ["d", "d-2"], ["d", "d-3"]]
        `shouldBe` ["d", "d", "d-2", "d-3", "d-2"]

    it "el día sale del nombre de la carpeta, también con -2 y en el ensayo" $
      map Auto.folderDay
          [ "dashboardF1-auto-viernes-2026-10-23-2"
          , "dashboardF1-auto-ensayo-2026-10-15"
          , "dashboardF1-vigia-viernes-2026-10-23"
          ]
        `shouldBe` [Just austinFriday, Just (fromGregorian 2026 10 15), Nothing]

  describe "Auto: lo que pide quien lo lanza" $ do
    it "el día, --horas, --ensayo y --log, en cualquier orden" $
      map Auto.parseLaunch [[], ["--ensayo", "--log", "/tmp/dev.txt", "--horas", "p1=11:50", "viernes"]]
        `shouldBe` [ Right Auto.bareLaunch
                   , Right Auto.bareLaunch
                       { Auto.laDay = Just "viernes", Auto.laHoras = Just "p1=11:50"
                       , Auto.laEnsayo = True, Auto.laLog = Just "/tmp/dev.txt" }
                   ]

    it "gp ocupa el sitio del día, con --calendario, en cualquier orden" $
      map Auto.parseLaunch [["gp"], ["--calendario", "/tmp/cal.json", "--ensayo", "gp"]]
        `shouldBe` [ Right Auto.bareLaunch {Auto.laGp = True}
                   , Right Auto.bareLaunch {Auto.laGp = True, Auto.laEnsayo = True, Auto.laCalendario = Just "/tmp/cal.json"}
                   ]

    it "lo que no se entiende no se adivina" $
      map (isLeft . Auto.parseLaunch)
          [ ["--horas"], ["--log"], ["viernes", "sabado"], ["--hora", "p1=11:50"]
          , ["--calendario"], ["gp", "viernes"], ["viernes", "gp"], ["gp", "gp"] ]
        `shouldBe` replicate 8 True

    it "--horas es de un día, --calendario del GP, y el ensayo del GP pide su calendario" $
      map (isJust . Auto.launchProblem)
          [ Auto.bareLaunch {Auto.laGp = True, Auto.laHoras = Just "p1=11:50"}
          , Auto.bareLaunch {Auto.laCalendario = Just "/tmp/cal.json"}
          , Auto.bareLaunch {Auto.laGp = True, Auto.laEnsayo = True}
          , Auto.bareLaunch {Auto.laGp = True, Auto.laEnsayo = True, Auto.laCalendario = Just "/tmp/cal.json"}
          , Auto.bareLaunch {Auto.laGp = True, Auto.laCalendario = Just "/tmp/cal.json"}
          , Auto.bareLaunch {Auto.laGp = True}
          , Auto.bareLaunch {Auto.laDay = Just "viernes", Auto.laHoras = Just "p1=11:50"}
          ]
        `shouldBe` [True, True, True, False, False, False, False]

    it "el modo es «desarrollo» solo con DASHBOARDF1_MODO=desarrollo; si no, «ver»" $
      map Auto.modeFrom [Just "desarrollo", Nothing, Just "ver", Just ""]
        `shouldBe` [Auto.Desarrollo, Auto.Ver, Auto.Ver, Auto.Ver]

    it "en «ver», a secas es el GP; un día y la relectura se niegan; en «desarrollo», nada cambia" $
      let day = Auto.bareLaunch {Auto.laDay = Just "viernes"}
          reread = Auto.bareLaunch {Auto.laGp = True, Auto.laRelectura = Just 5}
       in ( map (Auto.inMode Auto.Ver) [Auto.bareLaunch, day]
          , map (Auto.inMode Auto.Desarrollo) [Auto.bareLaunch, day]
          , map (Auto.modeProblem Auto.Ver) [Auto.bareLaunch {Auto.laGp = True}, day, reread]
          , map (isJust . Auto.modeProblem Auto.Desarrollo) [day, reread]
          )
            `shouldBe` ( [Auto.bareLaunch {Auto.laGp = True}, day]
                       , [Auto.bareLaunch, day]
                       , [ Nothing
                         , Just "el modo por día es de dashboardF1-autodev: dashboardF1-autodev viernes"
                         , Just "--relectura es del modo desarrollo: dashboardF1-autodev gp --relectura <minutos>" ]
                       , [False, False]
                       )

    it "en «ver», de cada día del GP solo las comprobaciones de arranque, a T−90; en «desarrollo», gpPlan" $
      ( map (\d -> (Auto.gdLabel d, Auto.gdPlan d)) (Auto.gpPlanFor Auto.Ver Auto.capAfterStart (novUtc 16 18 0) gpSeason)
      , Auto.gpPlanFor Auto.Desarrollo Auto.capAfterStart (novUtc 16 18 0) gpSeason
      )
        `shouldBe` ( [ ("jueves", [Auto.Planned (Auto.Checks Nothing) (novUtc 19 23 0) Nothing])
                     , ("viernes", [Auto.Planned (Auto.Checks Nothing) (novUtc 20 23 0) Nothing])
                     , ("sabado", [Auto.Planned (Auto.Checks Nothing) (novUtc 22 2 30) Nothing])
                     ]
                   , Auto.gpPlan Auto.capAfterStart (novUtc 16 18 0) gpSeason
                   )

    it "--relectura lleva minutos positivos, y es del GP" $
      ( map Auto.parseLaunch [["gp", "--relectura", "5"]]
      , map (isLeft . Auto.parseLaunch) [["gp", "--relectura"], ["gp", "--relectura", "0"], ["gp", "--relectura", "x"], ["gp", "--relectura", ""]]
      , isJust (Auto.launchProblem Auto.bareLaunch {Auto.laRelectura = Just 5})
      )
        `shouldBe` ( [Right Auto.bareLaunch {Auto.laGp = True, Auto.laRelectura = Just 5}]
                   , [True, True, True, True]
                   , True )

    it "las horas a mano son de México, ese día, y salen ordenadas" $
      map (Auto.parseHoras austinFriday) ["p1=11:30,p2=15:00", " P2=15:00 , p1=11:30 "]
        `shouldBe` [Right austinSlots, Right austinSlots]

    it "una hora mal escrita, una sesión que no existe o repetida: el mensaje, nada programado" $
      map (isLeft . Auto.parseHoras austinFriday)
          ["", "p1", "p4=11:30", "p1=25:00", "p1=11h30", "p1=11:30,p1=12:00"]
        `shouldBe` [True, True, True, True, True, True]

    it "la respuesta de /api/calendar: la lista, la página del clon, el 404 o lo que no se entiende" $
      -- El clon no conoce la ruta y responde con index.html (200, text/html), como
      -- toda ruta que la instancia no conoce.
      let entry = CalendarEntry "Practice 1" "United States Grand Prix" (atUtc 23 17 30) (atUtc 23 18 30)
          answer (code, ctype, body) = Auto.readCalendar code ctype body
       in map answer
            [ (200, Just "application/json;charset=utf-8", encode [entry])
            , (200, Just "text/html; charset=utf-8", "<!DOCTYPE html>\n<html lang=\"es\">")
            , (404, Nothing, "")
            , (500, Nothing, "")
            , (200, Just "application/json;charset=utf-8", "<html>")
            ]
            `shouldSatisfy` \answers -> case answers of
              [ Auto.Calendar [e], Auto.CalendarMissing, Auto.CalendarMissing
                , Auto.CalendarUnreadable "HTTP 500", Auto.CalendarUnreadable _ ] -> e == entry
              _ -> False

    it "la FALLA dice la causa; un calendario con sesiones, aunque no ese día, no es FALLA" $
      map Auto.calendarFailure [Auto.Calendar [], Auto.CalendarMissing, Auto.Calendar [calendarEntryAt 24]]
        `shouldBe` [ Just "lista vacía"
                   , Just "esta instancia no sirve el calendario (código anterior)"
                   , Nothing
                   ]

  describe "Auto: lo que enseña el comando" $ do
    it "la cabecera del día" $
      Auto.dayHeader austinFriday (Just "United States Grand Prix")
        `shouldBe` "Viernes 23 de octubre · United States Grand Prix · horas de México (UTC)"

    it "la tabla: lo de ahora dice «ahora»; cada pieza, su hora y lo que la para" $
      let rows = Auto.dayTable (atUtc 23 16 0) Nothing (Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots)
       in map (\needle -> any (needle `T.isInfixOf`) rows)
            [ "comprobaciones de arranque        ahora"
            , "OpenF1 en 200 cinco min seguidos tras la P2 · tope 21:00 (03:00)"
            , "grabación P1, sin cuenta          10:45 (16:45)    estado=Finalised de la P1 · tope 17:30 (23:30)"
            , "grabación P1, con cuenta          10:45 (16:45)    estado=Finalised de la P1 · tope 17:30 (23:30)"
            , "comprobaciones antes de la P2     14:15 (20:15)    —"
            ]
            `shouldBe` [True, True, True, True, True]

    it "con horas a mano, una columna con la hora tecleada de la sesión de cada fila" $
      let rows = Auto.dayTable (atUtc 23 16 0) (Just ("a mano", austinSlots)) (Auto.dayPlan Auto.capAfterStart (atUtc 23 16 0) austinSlots)
       in map (\needle -> any (needle `T.isInfixOf`) rows)
            [ "Qué                               Sesión (a mano)  Empieza"
            , "vigía                             —                ahora"
            , "grabación P1, sin cuenta          11:30 (17:30)    10:45 (16:45)    estado=Finalised"
            , "comprobaciones antes de la P2     15:00 (21:00)    14:15 (20:15)    —"
            ]
            `shouldBe` [True, True, True, True]

    it "con las horas de Jolpica, la columna dice de dónde salen" $
      take 1 (Auto.dayTable (atUtc 23 16 0) (Just ("Jolpica", austinSlots)) [])
        `shouldBe` ["  Qué                               Sesión (Jolpica) Empieza          Para (lo primero que llegue)"]

    it "las horas de Jolpica de ese día, con el nombre del feed (respuesta real, sin sprint y con sprint)" $
      ( fmap (Auto.slotsOn austinFriday) (Auto.jolpicaSlots jolpicaRaces)
      , fmap (map Auto.slotName . Auto.slotsOn (fromGregorian 2026 10 10)) (Auto.jolpicaSlots jolpicaRaces)
      )
        `shouldBe` (Right austinSlots, Right ["Sprint", "Qualifying"])

    it "una respuesta de Jolpica que no es la temporada no se adivina" $
      map (isLeft . Auto.jolpicaSlots) ["", "{}", "{\"MRData\":{\"RaceTable\":{\"Races\":[{\"date\":\"2026-10-25\"}]}}}"]
        `shouldBe` [True, True, True]

    it "las horas de Jolpica salen por carrera: la carrera primero y después P1, P2, P3, Q, SQ y sprint" $
      map Auto.slotName <$> Auto.jolpicaSlots jolpicaRaces
        `shouldBe` Right
          [ "Race", "Practice 1", "Qualifying", "Sprint Qualifying", "Sprint"
          , "Race", "Practice 1", "Practice 2", "Practice 3", "Qualifying" ]

    it "el comando relleno con unas horas se vuelve a leer igual (ida y vuelta por --horas)" $
      ( Auto.horasFlag austinSlots
      , Auto.parseHoras austinFriday (Auto.horasFlag austinSlots)
      )
        `shouldBe` ("p1=11:30,p2=15:00", Right austinSlots)

    it "el OK tardío: lo que pasa a «ahora», la tanda que sobra y la sesión que pasó su tope; a tiempo, nada" $
      let seen at cap = (at, Auto.dayPlan cap at austinSlots)
          lines' (shown, plan) okAt cap = Auto.lateOkLines shown plan okAt (Auto.dayPlan cap okAt austinSlots)
       in ( lines' (seen (atUtc 23 16 30) Auto.capAfterStart) (atUtc 23 16 52) Auto.capAfterStart
          , lines' (seen (atUtc 23 16 30) Auto.capAfterStart) (atUtc 23 16 40) Auto.capAfterStart
          , lines' (seen (atUtc 23 17 40) (15 * 60)) (atUtc 23 17 50) (15 * 60)
          )
            `shouldBe` ( [ "10:52 (16:52) cambia   el OK llegó tarde; la tabla era de las 10:30"
                         , "10:52 (16:52) cambia   grabación P1, sin cuenta · 10:45 (16:45) → ahora"
                         , "10:52 (16:52) cambia   grabación P1, con cuenta · 10:45 (16:45) → ahora"
                         , "10:52 (16:52) cambia   comprobaciones antes de la P1 · 10:45 (16:45) → no se programa (la cubren las de arranque)"
                         ]
                       , []
                       , [ "11:50 (17:50) cambia   el OK llegó tarde; la tabla era de las 11:40"
                         , "11:50 (17:50) cambia   grabación P1, sin cuenta · ahora → no se programa (pasó su tope, 11:45 (17:45))"
                         , "11:50 (17:50) cambia   grabación P1, con cuenta · ahora → no se programa (pasó su tope, 11:45 (17:45))"
                         ]
                       )

    it "lo que decía el calendario, en una línea" $
      Auto.slotsSummary austinSlots `shouldBe` "P1 11:30, P2 15:00"

    it "la hora del temporizador va en UTC" $
      Auto.onCalendar (atUtc 23 16 45) `shouldBe` "2026-10-23 16:45:00 UTC"

    it "cancela dice de qué día es lo que para, y con el GP, de cuáles" $
      map Auto.cancelHeader [[austinFriday], [], [fromGregorian 2026 11 19, fromGregorian 2026 11 20, fromGregorian 2026 11 21]]
        `shouldBe` ["Se paran (viernes 23):", "Se paran:", "Se paran (jueves 19, viernes 20, sábado 21):"]

    it "cancela escribe en cada carpeta con algo en systemd, y la de -2 no se confunde con la suya" $
      Auto.foldersWithUnits
          [ "dashboardF1-auto-jueves-2026-11-19", "dashboardF1-auto-viernes-2026-11-20"
          , "dashboardF1-auto-viernes-2026-11-20-2", "dashboardF1-auto-sabado-2026-11-21" ]
          [ "dashboardF1-auto-jueves-2026-11-19-vigia.timer"
          , "dashboardF1-auto-viernes-2026-11-20-2-grabacion-p3.service"
          , "dashboardF1-auto-sabado-2026-11-21-comprobaciones-inicio.timer" ]
        `shouldBe` [ "dashboardF1-auto-jueves-2026-11-19", "dashboardF1-auto-viernes-2026-11-20-2"
                   , "dashboardF1-auto-sabado-2026-11-21" ]

    it "la cabecera de la vista sale de la carpeta" $
      Auto.viewHeader "~/MOPER" "dashboardF1-auto-viernes-2026-10-23-2"
        `shouldBe` "Viernes 23 · ~/MOPER/dashboardF1-auto-viernes-2026-10-23-2/"

    it "la cabecera dice la carpeta que se usa, también fuera del home" $
      Auto.viewHeader "/datos/f1" "dashboardF1-auto-viernes-2026-10-23-2"
        `shouldBe` "Viernes 23 · /datos/f1/dashboardF1-auto-viernes-2026-10-23-2/"

    it "la carpeta se enseña con ~ solo si está dentro del home" $
      map (Auto.displayBase "/home/piloto")
          ["/home/piloto/MOPER", "/home/piloto", "/home/pilotos/MOPER", "/datos/f1", "/datos/f1/"]
        `shouldBe` ["~/MOPER", "~", "/home/pilotos/MOPER", "/datos/f1", "/datos/f1"]

  describe "Auto.Context.pieceProcess" $ do
    -- Los sockets del 3 en adelante que ve abiertos un hijo lanzado con ese proceso mientras
    -- la suite tiene uno suyo abierto, como «descriptor destino». El 0, el 1 y el 2 no
    -- cuentan: el hijo los hereda a propósito de quien lanza la suite, que puede tener un
    -- socket en la entrada estándar.
    let listFds = "for f in /proc/$$/fd/*; do echo \"${f##*/} $(readlink \"$f\")\"; done"
        fromThree l = case reads (takeWhile (/= ' ') l) :: [(Int, String)] of
          [(n, "")] -> n >= 3
          _         -> False
        socketsSeen spec =
          bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \_ -> do
            (_, out, _, ph) <- createProcess spec {std_out = CreatePipe}
            fds <- maybe (pure "") hGetContents out
            seen <- evaluate (filter (\l -> fromThree l && ("socket:" `isPrefixOf` drop 1 (dropWhile (/= ' ') l))) (lines fds))
            _ <- evaluate (length (concat seen))
            seen <$ waitForProcess ph
    it "el hijo no hereda un socket abierto en quien lo lanza" $
      socketsSeen (pieceProcess "sh" ["-c", listFds]) `shouldReturn` []
    it "control: lanzado sin ella, sí lo hereda" $
      socketsSeen (proc "sh" ["-c", listFds]) >>= (`shouldSatisfy` (not . null))
    it "y le llega la salida que se le da" $ do
      (_, out, _, ph) <- createProcess (pieceProcess "sh" ["-c", "echo hola"]) {std_out = CreatePipe}
      said <- maybe (pure "") hGetContents out
      _ <- evaluate (length said)
      _ <- waitForProcess ph
      said `shouldBe` "hola\n"

  describe "Auto: la carpeta contra systemd" $ do
    it "lo de systemd, por descripción (salida real de list-units): pendiente con su hora, corriendo, falló" $
      Auto.unitStates
          (fromMaybe [] (decodeStrictText systemdUnits))
          [Auto.TimerRow "dashboardF1-auto-viernes-2026-10-23-grabacion-p1.timer" (Just 1792773900000000)]
        `shouldBe` [ ("grabación P1, sin cuenta", "pendiente · 10:45 (16:45)")
                   , ("vigía", "corriendo")
                   , ("comprobaciones de arranque", "falló")
                   ]

    it "un temporizador que ya disparó y cuya pieza corre (next: null, salida real) no tumba la lectura" $
      Auto.unitStates
          (fromMaybe [] (decodeStrictText systemdUnits))
          (fromMaybe [] (decodeStrictText systemdTimers))
        `shouldBe` [ ("grabación P1, sin cuenta", "pendiente · 10:45 (16:45)")
                   , ("vigía", "corriendo")
                   , ("comprobaciones de arranque", "falló")
                   ]

    it "pendiente según la carpeta: lo programado que no arrancó ni se canceló" $
      let p = Auto.Planned
          launched = atUtc 23 16 0
          programmed = map (Auto.programLine launched)
            [ p (Auto.Checks Nothing) launched Nothing
            , p (Auto.Recording Auto.WithoutAccount "Practice 1") (atUtc 23 16 45) Nothing
            , p (Auto.Checks (Just "Practice 1")) (atUtc 23 16 45) Nothing
            ]
          fired =
            [ Auto.startLine launched "comprobaciones de arranque"
            , Auto.startLine (atUtc 23 16 45) "grabación P1, sin cuenta"
            , Auto.checksSummary launched "comprobaciones de arranque" [("OpenF1", Auto.Ok)]
            ]
       in ( Auto.expectedPending (programmed <> fired)
          , Auto.expectedPending (programmed <> [Auto.cancelLine (atUtc 23 16 10)])
          )
            `shouldBe` (["comprobaciones antes de la P1"], [])

    it "justo tras programar, lo de «ahora» aún no disparó y no es AVISO (el ensayo)" $
      let launched = atUtc 15 18 43
          programmed = map (Auto.programLine launched)
            [ Auto.Planned (Auto.Checks Nothing) launched Nothing
            , Auto.Planned Auto.Vigia launched Nothing
            ]
       in Auto.reconcile (Auto.expectedPending programmed)
            [ ("comprobaciones de arranque", "pendiente · 12:43 (18:43)")
            , ("vigía", "pendiente · 12:43 (18:43)")
            ]
            `shouldBe` []

    it "si la carpeta y systemd no cuadran, un AVISO por cada lado" $
      ( Auto.reconcile ["vigía"] [("vigía", "pendiente · 10:00 (16:00)")]
      , Auto.reconcile ["vigía"] [("grabación P1, sin cuenta", "pendiente · 10:45 (16:45)")]
      )
        `shouldBe` ( []
                   , [ "AVISO  programado y no está en systemd: vigía"
                     , "AVISO  en systemd y no en la carpeta: grabación P1, sin cuenta"
                     ]
                   )

    it "una pieza que se repite, mientras dispara, corre y no es AVISO; si no está de ningún modo, sí" $
      let programmed = [Auto.masterWatchLine (atUtc 23 16 0) 60, Auto.relecturaLine (atUtc 23 16 0) 60]
          expected = Auto.expectedPending programmed
       in ( Auto.reconcile expected [("master cada hora", "corriendo"), ("relectura de horas", "pendiente · 11:00 (17:00)")]
          , Auto.reconcile expected [("relectura de horas", "corriendo")]
          )
            `shouldBe` ([], ["AVISO  programado y no está en systemd: master cada hora"])

-- * Propiedades

-- | @points@\/@wins@ llegan de Ergast como enteros en cadena; es la forma que
-- 'parseNum' tiene que recuperar sin excepción.
-- Un refresco con ninguna petición enviada todavía, por nombre de campo.
pollOf :: Bool -> Maybe a -> Bool -> Poll a
pollOf inFlight shown failed =
  pollIdle {pollInFlight = inFlight, pollShown = shown, pollLastFailed = failed}

roundTripsInt :: Int -> Property
roundTripsInt n = parseNum (T.pack (show n)) === Just (fromIntegral n)

-- | Generalización de la anterior a los medios puntos ("18.5") que Ergast publica
-- en carreras suspendidas. El 'Arbitrary' de 'Double' de QuickCheck no genera
-- @NaN@\/@Infinity@, así que la igualdad estricta es correcta aquí.
roundTripsDouble :: Double -> Property
roundTripsDouble d = parseNum (T.pack (show d)) === Just d

-- | El invariante que hace segura la función: sea cual sea la serie, todo punto
-- cae dentro del lienzo, con cualquiera de los dos escalados. Cubre de golpe las dos divisiones por cero y los
-- desbordamientos de escala que ningún caso concreto va a adivinar.
--
-- El 'Arbitrary' de 'Double' de QuickCheck no genera @NaN@\/@Infinity@ (mismo
-- supuesto que 'roundTripsDouble'), así que la serie generada es siempre finita —
-- que es también lo que garantiza el @_num@ del microservicio.
staysInsideViewBox :: ([Double] -> [(Double, Double)]) -> [Double] -> Bool
staysInsideViewBox points xs = all inside (points xs)
  where
    inside (x, y) =
      x >= 0 && x <= chartWidth && y >= chartPad && y <= chartHeight - chartPad

-- | El tope de marcas se cumple en cualquier serie, y el cero, que es «iban
-- empatados», no falta nunca mientras haya datos.
-- | Con retraso cero, lo enseñado es lo último que llegó, sea cual sea el ritmo de
-- las llegadas (varias en el mismo segundo incluidas).
delayZeroShowsNewest :: [(NonNegative Int, Char)] -> Property
delayZeroShowsNewest steps = delayedShown 0 now xs === newest
  where
    times  = scanl1 (+) (map (getNonNegative . fst) steps)
    xs     = reverse (zip times (map snd steps))
    now    = if null times then 0 else last times
    newest = case xs of
      (_, x) : _ -> Just x
      []         -> Nothing

fewTicksWithZero :: [Double] -> Property
fewTicksWithZero xs =
  (length ticks <= 8) .&&. (null xs || 0 `elem` [v | (v, _, _) <- ticks])
  where
    ticks = axisTicks xs

-- | Alargar solo puede ensanchar: la curva escalada con el rango del eje nunca se
-- sale de él.
axisRangeContainsDelta :: [Double] -> Bool
axisRangeContainsDelta xs = alo <= dlo && ahi >= dhi
  where
    (alo, ahi) = axisRange xs
    (dlo, dhi) = deltaRange xs

-- | Pintar la fila solo añade su alto al contenido, así que el veredicto no cambia
-- con ella, tenga una línea, dos o ninguna: es lo que impide que «Eje y valores» se
-- apague y se encienda sola.
--
-- En px enteros, para que sumar y restar el alto de la fila sea exacto.
measuredFitAgrees :: NonNegative Int -> NonNegative Int -> Bool
measuredFitAgrees (NonNegative c) (NonNegative x) =
  all (== valuesFitMeasured client content 0)
    [ valuesFitMeasured client (content + row) row
    | row <- [singleRowHeight, valuesRowHeight] ]
  where
    client  = fromIntegral (5 * c)
    content = fromIntegral (5 * x)

-- | Con la tarjeta en dos columnas no sobra ni falta ancho.
-- Los anchos generados se multiplican por 10 para cubrir tarjetas reales (0–1000
-- px): el 'Arbitrary' de 'Double' se queda cerca de 100.
twoColumnsAddUp :: NonNegative Double -> Bool
twoColumnsAddUp (NonNegative x) =
  clStacked l || abs (clControl l + columnGap + clChart l - inner) < 1e-9
  where
    inner = 10 * x
    l     = cardLayout inner

controlWithinBounds :: NonNegative Double -> Bool
controlWithinBounds (NonNegative x) =
  w >= carSelectWidth && w <= controlMaxWidth
  where
    w = controlWidth (10 * x)

-- | Comprobado por muestreo y no con la cuenta del módulo: 200 puntos por tramo de
-- la curva, ninguno dentro de la caja de un número.
insideLabelsClear :: Bool -> NonNegative Double -> [Double] -> Bool
insideLabelsClear right (NonNegative x) xs = all ok (insideAxisLabels side width xs)
  where
    side  = if right then SideRight else SideLeft
    width = 60 + 10 * x
    curve = [ (curveInset + px / chartWidth * (width - 2 * curveInset), py)
            | (px, py) <- axisPoints xs ]
    samples =
      curve
        ++ [ (x1 + t * (x2 - x1), y1 + t * (y2 - y1))
           | ((x1, y1), (x2, y2)) <- zip curve (drop 1 curve)
           , k <- [0 .. 200 :: Int]
           , let t = fromIntegral k / 200
           ]
    ok (a, y, _) =
      a >= lowest - 1e-9 && a + valueWidth <= highest + 1e-9
        && not (any (inside a y) samples)
    (lowest, highest) = if right then (width / 4, width) else (0, width * 3 / 4)
    inside a y (sx, sy) =
      sx > a + 1e-6 && sx < a + valueWidth - 1e-6 && abs (sy - y) < valueHeight / 2

-- | Lo que hace que apilar y meter el eje sean umbrales y no intervalos sueltos.
valuesFitMonotone :: NonNegative Double -> NonNegative Double -> Bool
valuesFitMonotone (NonNegative x) (NonNegative d) =
  valuesFit (10 * x) <= valuesFit (10 * x + d)

-- | Lo que hace del «VS» al lado un umbral: al ensanchar la tabla no vuelve a bajar.
vsBesideMonotone :: NonNegative Double -> NonNegative Double -> Bool
vsBesideMonotone (NonNegative x) (NonNegative d) =
  vsBeside (10 * x) <= vsBeside (10 * x + d)

-- | Lo que hace legible el eje: cada marca más abajo que la anterior, todas dentro
-- del lienzo (con la holgura de 'axisTicks' en los extremos) y ninguna etiqueta
-- repetida, que es lo que el paso mínimo de @0.001@ garantiza con tres decimales.
ticksReadable :: [Double] -> Bool
ticksReadable xs =
  and (zipWith (<) ys (drop 1 ys))
    && all inside ys
    && length (nub labels) == length labels
  where
    ticks  = axisTicks xs
    ys     = [y | (_, y, _) <- ticks]
    labels = [label | (_, _, label) <- ticks]
    inside y = y >= chartPad - 1e-6 && y <= chartHeight - chartPad + 1e-6

-- | Con la ventana del feed abierta el veredicto no depende de nada más: ni de
-- cuándo preguntó el último lector, ni de si preguntó alguna vez.
--
-- Es el invariante que protege el presupuesto durante una carrera, que es cuando
-- OpenF1 contesta @401@ y cada bajada sería gasto en balde. Los casos de ejemplo
-- fijan dos instantes; esto recorre los pares que a nadie se le ocurriría escribir,
-- incluidos los que ponen al lector en el futuro.
-- | Con una sola sesión cuya ventana ya abrió, la ventana está abierta si y solo si
-- no se vio finalización o se vio antes de la hora de arranque. Los desplazamientos
-- son segundos: desde la apertura para el instante, desde la hora para la señal.
closesOnlyFromStart :: NonNegative Int -> Maybe Int -> Property
closesOnlyFromStart (NonNegative sinceOpening) finalisedOffset =
  feedWindowOpen now [malasiaP1] finalisedAt === maybe True (< 0) finalisedOffset
  where
    now         = addUTCTime (fromIntegral sinceOpening) opening
    opening     = addUTCTime (negate feedWindowLead) malasiaP1
    finalisedAt = (\s -> addUTCTime (fromIntegral s) malasiaP1) <$> finalisedOffset

neverAsksInsideFeedWindow :: Int -> Maybe Int -> Bool
neverAsksInsideFeedWindow nowOffset askedOffset =
  clockVerdict now True lastAsked `elem` [ClockFeedPhoto, ClockFeedAsked]
  where
    now       = secondsFromRaceStart nowOffset
    lastAsked = secondsFromRaceStart <$> askedOffset

    secondsFromRaceStart s = addUTCTime (fromIntegral s) raceStartsAt

-- | Con la ventana abierta, el reloj se salta la foto si y solo si la página
-- preguntó hace entre 0 y menos de un periodo. Los desplazamientos son segundos
-- desde la salida de la carrera.
skipsPhotoOnlyWhenAskedThisPeriod :: Int -> Maybe Int -> Property
skipsPhotoOnlyWhenAskedThisPeriod nowOffset askedOffset =
  (clockVerdict now True lastAsked == ClockFeedAsked)
    === maybe False (\a -> let d = nowOffset - a in d >= 0 && d < 20) askedOffset
  where
    now       = secondsFromRaceStart nowOffset
    lastAsked = secondsFromRaceStart <$> askedOffset

    secondsFromRaceStart s = addUTCTime (fromIntegral s) raceStartsAt

-- | El invariante que hace usable al imán, y el que no se ve mirando: pegar algo
-- ya pegado no lo mueve. Sin él, arrastrar dos veces desplazaría el widget sin
-- que el usuario lo pida.
--
-- Va sobre __cualquier__ número de divisiones y no solo sobre las que dividen a
-- 120, porque el doble redondeo —a celda, y de vuelta a unidades— es justamente
-- donde podría perderse: 24 no divide entre 5 ni entre 7 (riesgo escrito el
-- 2026-09-03), así que esas rejillas tienen paso no entero.
snapIsIdempotent :: Int -> Int -> Property
snapIsIdempotent d v = snapTo d (snapTo d v) === snapTo d v

-- | El imán nunca escupe una coordenada fuera del lienzo, ni siquiera partiendo
-- de una que ya lo estaba.
snapStaysInCanvas :: Int -> Int -> Property
snapStaysInCanvas d v = r >= 0 .&&. r <= canvasSpan
  where r = snapTo d v

-- | Un layout al que se llega arrastrando, con el de fábrica del que sale: Race
-- Overview o Qualy con de 0 a 6 gestos encima ('gestureOn'), de los que los que el
-- tablero no deja se saltan. Solo salen layouts que un usuario puede tener.
reachableLayout :: Gen ([WidgetConfig], [WidgetConfig])
reachableLayout = do
  factory  <- elements [raceOverviewCards, qualyCards]
  n        <- choose (0, 6)
  gestures <- vectorOf n arbitrary
  pure (factory, foldl step factory gestures)
  where
    step l (i, resize, a, b) = fromMaybe l (applyDrag gridDivisions l (gestureOn l i resize a b))

-- | Mover o estirar la tarjeta @i@ de @l@ hasta un sitio cualquiera, también fuera
-- del lienzo.
gestureOn :: [WidgetConfig] -> Int -> Bool -> Int -> Int -> Drag
gestureOn l i resize a b
  | resize    = ResizeTo (widgetId held) (a `mod` 130) (b `mod` 130)
  | otherwise = MoveTo (widgetId held) (a `mod` 140 - 10) (b `mod` 140 - 10)
  where
    held = l !! (i `mod` length l)

-- | @l@ tiene los widgets de @start@ en el mismo orden, sin solapes y cabiendo en el
-- lienzo.
validAfter :: [WidgetConfig] -> [WidgetConfig] -> Bool
validAfter start l =
  map widgetId l == map widgetId start
    && all fitsAt l
    && and [ not (overlaps x y) | (m, x) <- zip [0 :: Int ..] l, (n, y) <- zip [0 ..] l, m < n ]

-- | Cualquier gesto sobre @start@, mover o estirar: o no se deja, o deja un layout
-- válido ('validAfter').
dragKeepsLayoutValid :: [WidgetConfig] -> Int -> Bool -> Int -> Int -> Bool
dragKeepsLayoutValid start i resize a b =
  maybe True (validAfter start) (applyDrag gridDivisions start (gestureOn start i resize a b))

-- | Un recorrido desde @factory@ con el imán siempre puesto y cada gesto pegado a la
-- rejilla, como lo pega 'Common.Carry.pushed': en ningún paso que se deja crece, a
-- lo ancho o a lo alto, una tarjeta que no es la que se lleva. Los que no se dejan
-- se saltan.
snappedWalkNoneGrows :: [WidgetConfig] -> [(Int, Bool, Int, Int)] -> Bool
snappedWalkNoneGrows = go
  where
    go _ [] = True
    go l ((i, resize, a, b) : rest) =
      let g = snapDrag (gestureOn l i resize a b)
      in case applyDrag gridDivisions l g of
           Nothing -> go l rest
           Just l' -> not (grownBesides (dragged g) l l') && go l' rest
    snapDrag (MoveTo w x y)   = MoveTo w (snapTo gridDivisions x) (snapTo gridDivisions y)
    snapDrag (ResizeTo w x y) = ResizeTo w (snapTo gridDivisions x) (snapTo gridDivisions y)
    dragged (MoveTo w _ _)   = w
    dragged (ResizeTo w _ _) = w

-- | Si alguna tarjeta de @old@ que no es @held@ es más ancha o más alta en @new@.
grownBesides :: WidgetId -> [WidgetConfig] -> [WidgetConfig] -> Bool
grownBesides held old new =
  or [ wcW q > wcW p || wcH q > wcH p
     | p <- old, q <- new, widgetId p == widgetId q, widgetId p /= held ]

-- | Con el imán o sin él, cada tarjeta que no es la que se lleva se aparta una vez y
-- por un eje: conserva su x y su ancho, o su y y su alto. Que no crezca no es regla
-- con los gestos de 'gestureOn', que no van pegados: con el imán, si la cadena
-- encoge, el redondeo a la rejilla y la del borde pueden hacerla crecer. Con el gesto
-- pegado, ninguna crece ('snappedWalkNoneGrows').
pushedKeepOneAxis :: [WidgetConfig] -> Bool -> Int -> Bool -> Int -> Int -> Bool
pushedKeepOneAxis start magnet i resize a b =
  case applyDrag (if magnet then gridDivisions else 0) start (gestureOn start i resize a b) of
    Nothing -> True
    Just l  -> and [ oneAxis p q | p <- start, q <- l, widgetId p == widgetId q, widgetId p /= held ]
  where
    held = widgetId (start !! (i `mod` length start))
    oneAxis p q = (wcX p == wcX q && wcW p == wcW q) || (wcY p == wcY q && wcH p == wcH q)

-- | La tarjeta que se lleva no encoge nunca y acaba donde se pidió, recortado al
-- lienzo.
moveKeepsHeld :: [WidgetConfig] -> Int -> Int -> Int -> Bool
moveKeepsHeld start i a b =
  case applyDrag gridDivisions start (MoveTo (widgetId held) x y) of
    Nothing -> True
    Just l  -> case filter ((== widgetId held) . widgetId) l of
      [h] -> wcW h == wcW held && wcH h == wcH held
               && wcX h == max 0 (min (canvasSpan - wcW held) x)
               && wcY h == max 0 (min (canvasSpan - wcH held) y)
      _   -> False
  where
    held = start !! (i `mod` length start)
    x = a `mod` 140 - 10
    y = b `mod` 140 - 10

-- | Se coja la tarjeta que se coja de @start@, por el título o por la esquina, y se
-- lleve a donde se lleve, con el imán o sin él: si se deja, el contorno es donde queda
-- la que se lleva y soltar deja lo que se pinta; si no, soltar deja la foto.
carryShowsDrop :: [WidgetConfig] -> Int -> Bool -> Bool -> Bool -> Int -> Int -> Bool
carryShowsDrop start i corner magnet alt a b =
  case sceneHeld s of
    Just h | heldFits h ->
      dropped == sceneCards s
        && sceneTarget s == find ((== heldId h) . widgetId) (sceneCards s)
    _ -> dropped == start
  where
    (s, dropped) = dragOn start i corner magnet alt a b

-- | Lo guardado de cualquier layout que deje el arrastre desde @start@ vuelve tal
-- cual sobre su layout de fábrica.
savedDropRoundTrips
  :: [WidgetConfig] -> [WidgetConfig] -> Int -> Bool -> Bool -> Bool -> Int -> Int -> Bool -> Bool
savedDropRoundTrips factory start i corner magnet alt a b right =
  restoreLayout factory (Just (saveLayout shown)) == FromSaved shown
  where
    shown        = Shown { shownControls = sides, shownGroups = [], shownCards = dropped, shownTableColumns = Map.empty, shownPairs = [] }
    (_, dropped) = dragOn start i corner magnet alt a b
    sides        = Map.map (\c -> if right then c { ccSide = otherSide (ccSide c) } else c)
                     (factoryControls factory)

-- | Coger la tarjeta @i@ de @start@ por el título o por la esquina, llevar el puntero
-- a un sitio cualquiera (también fuera del lienzo) y soltar: lo que se pinta justo
-- antes de soltar y lo que queda.
dragOn :: [WidgetConfig] -> Int -> Bool -> Bool -> Bool -> Int -> Int -> (Scene, [WidgetConfig])
dragOn start i corner magnet alt a b = (scene magnet moved, boardLayout (stepBoard magnet Release moved))
  where
    held    = widgetId (start !! (i `mod` length start))
    grip    = if corner then ByCorner else ByTitle
    grabbed = stepBoard magnet (Press held grip (700, 500) (1200, 600)) (boardOf start)
    moved   = stepBoard magnet (Point (fromIntegral (a `mod` 2000 - 400), fromIntegral (b `mod` 1000 - 200)) alt) grabbed

-- | Tras 'clampToMin' el ancho y el alto cumplen los mínimos del tipo, venga como
-- venga la entrada. Es la garantía entera de la función; lo que NO garantiza —que
-- el widget quepa— es de 'fitsAt' (2026-09-04 c).
clampReachesMin :: WidgetType -> Int -> Int -> Int -> Int -> Bool
clampReachesMin t x y w h =
  wcW c >= minWidthFor (widgetType r) && wcH c >= minHeightFor (widgetType r)
  where
    r = rect t (x, y, w, h)
    c = clampToMin r

-- | Que A se encime con B y que B se encime con A son la misma pregunta. Si no lo
-- fueran, el resultado dependería del orden de la lista de widgets — que es
-- exactamente lo que el lienzo libre dejó de significar.
overlapIsSymmetric :: WidgetType -> WidgetType -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Property
overlapIsSymmetric ta tb ax ay aw ah bx by bw bh = overlaps a b === overlaps b a
  where
    a = rect ta (ax, ay, aw, ah)
    b = rect tb (bx, by, bw, bh)

-- * Helpers

-- | 'WidgetConfig' de usar y tirar con un rectángulo dado. El 'WidgetId' se
-- deriva del tipo y de la posición porque aquí no se prueba la identidad; para
-- los layouts fijos, 'rectNamed' pone el id de verdad.
rect :: WidgetType -> (Int, Int, Int, Int) -> WidgetConfig
rect = rectNamed "w"

-- | Todos los tipos de widget, en el orden de la prueba de los mínimos medidos.
-- Escrita a mano: un tipo nuevo hay que añadirlo aquí, y nada avisa si falta.
allTypes :: [WidgetType]
allTypes =
  [ LiveTiming, LapComparison, HistoricalStats
  , ConstructorStats, TyreStrategy, RaceControlLog, TrackWeather, TeamRadioLog, Custom ]

-- | Un tipo cualquiera, para los casos que valen sea cual sea el widget.
anyType :: Gen WidgetType
anyType = elements allTypes

-- | Espejo de 'rect' con el 'WidgetId' explícito, para que los fallos del bloque
-- de los layouts fijos digan __qué widget__ y no «el tercero».
rectNamed :: T.Text -> WidgetType -> (Int, Int, Int, Int) -> WidgetConfig
rectNamed wid wt (x, y, w, h) = WidgetConfig
  { widgetId      = WidgetId wid
  , widgetType    = wt
  , params        = noParams
  , widgetVisible = True
  , widgetGroups  = []
  , wcX           = x
  , wcY           = y
  , wcW           = w
  , wcH           = h
  }

-- | El estilo que un rectángulo __debe__ producir, escrito a mano y __no__ con
-- 'spanCss': si el esperado llamara a la función bajo prueba, cambiar el
-- denominador o el orden de las declaraciones dejaría el caso verde. Aquí el
-- @120@, el orden y el separador son literales, así que cualquiera de las tres
-- cosas se nota.
expectedSlot :: (Int, Int, Int, Int) -> T.Text
expectedSlot (x, y, w, h) = T.intercalate "; "
  [ "left: calc("   <> n x <> " * 100% / 120)"
  , "top: calc("    <> n y <> " * 100% / 120)"
  , "width: calc("  <> n w <> " * 100% / 120)"
  , "height: calc(" <> n h <> " * 100% / 120)"
  ]
  where n = T.pack . show

-- | Los rectángulos de los layouts fijos de la página ('Common.FixedLayouts'). Qualy
-- es el caso límite del rectángulo: el lienzo entero.
raceOverviewCards, qualyCards, strategyCards, raceCards :: [WidgetConfig]
raceOverviewCards = widgets Fixed.raceOverview
qualyCards = widgets Fixed.qualy
strategyCards = widgets Fixed.strategy
raceCards = widgets Fixed.race

-- | El instante tal cual lo emite @\/api\/live@ en la cabecera @X-Data-Fetched-At@
-- (2026-09-11 (b)): UTC, sin fracción de segundo. Es el mismo que produce
-- 'fetchInstant' del bloque de @Handler.Live@, aquí como texto porque es lo que
-- el widget recibe.
fetchedAtIso :: T.Text
fetchedAtIso = "2026-09-11T14:03:22Z"

-- | Indicador de una tarjeta __con algo en pantalla y sin fuente__, que es el caso
-- normal. El que no tiene nada se escribe entero, porque es la excepción y conviene
-- que se lea como tal; los que llevan fuente usan 'shownFrom'.
--
-- __Trae la sesión rodando__, que es lo que hace significativos los modificadores
-- del directo. El caso contrario se escribe con 'offAir' encima, para que cada caso
-- enseñe qué es lo que cambia.
shownAs :: Maybe Origin -> Maybe T.Text -> Bool -> Indicator
shownAs origin fetched failed =
  Indicator
    { indShown     = True
    , indOrigin    = origin
    , indSource    = Nothing
    , indFetched   = fetched
    , indFailed    = failed
    , indRunning   = True
    , indFinalised = False
    , indPast      = False
    }

shownFrom :: Source -> Maybe Origin -> Maybe T.Text -> Bool -> Indicator
shownFrom source origin fetched failed =
  (shownAs origin fetched failed) {indSource = Just source}

-- | El mismo indicador sin sesión rodando, que es el estado normal entre grandes
-- premios.
offAir :: Indicator -> Indicator
offAir i = i {indRunning = False}

-- | Lo que el punto ve en la otra punta: lo guardado del feed, con la sesión
-- finalizada y sin rodar, según si el último refresco falló.
finalisedFeed :: Bool -> Indicator
finalisedFeed failed =
  (offAir (shownFrom Feed (Just Cached) (Just fetchedAtIso) failed)) {indFinalised = True}

-- | Todos los estados que el __punto__ distingue: las cuatro procedencias (contando
-- la desconocida) y el hueco de antes de la primera respuesta, cada uno por si el
-- último refresco volvió o no, y todo ello por si hay sesión rodando.
--
-- __El total no se escribe aquí a propósito.__ Un número en la prosa envejece al
-- añadir una dimensión y sigue cuadrando consigo mismo: los casos preguntan por la
-- lista, no por su tamaño.
--
-- __La sesión rodando dobla la lista aunque no todas las ramas la miren__, y ahí
-- está su utilidad: un caso que pregunte «¿cuántos de TODOS llevan la clase del
-- directo?» solo puede contestar bien si los que no deberían llevarla también están
-- dentro.
--
-- __La fuente no entra en la lista__, y no por olvido: 'indicatorClass' no la lee, y
-- meterla duplicaría cada estado sin añadir ninguno. Que no la lea lo afirma su
-- propio caso, no esta lista.
--
-- Existe para que los casos puedan preguntar «¿cuántos de TODOS hacen X?» en vez
-- de enumerar los que se espera que lo hagan, que es lo que deja fuera al estado
-- que alguien añada mañana.
everyIndicator :: [Indicator]
everyIndicator = concatMap bothWays withSession
  where
    bothWays i = [i, offAir i]

    withSession =
      [ shownAs (Just Fresh)  Nothing             failed | failed <- [False, True] ]
        <> [ shownAs (Just Recent) (Just fetchedAtIso) failed | failed <- [False, True] ]
        <> [ shownAs (Just Cached) (Just fetchedAtIso) failed | failed <- [False, True] ]
        <> [ shownAs (Just Sample) Nothing             failed | failed <- [False, True] ]
        <> [ shownAs Nothing       Nothing             failed | failed <- [False, True] ]
        <> [ (shownAs Nothing Nothing failed) {indShown = False} | failed <- [False, True] ]

-- | Decodifica un fixture y aplana la clasificación de pilotos. Un fixture que no
-- decodifica es un error del test, no un fallo del código bajo prueba: por eso
-- aborta con el mensaje de aeson en vez de degradar a @[]@ silenciosamente (que
-- volvería verdes los tests de lista vacía por la razón equivocada).
driverStatsOf :: ByteString -> [HistoricalStat]
driverStatsOf = assembleStats . decodeRoot

-- | Espejo de 'driverStatsOf' para constructores.
constructorStatsOf :: ByteString -> [HistoricalStat]
constructorStatsOf = assembleConstructorStats . decodeRoot

decodeRoot :: ByteString -> Root
decodeRoot raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

-- | Espejo de 'driverStatsOf' para el área Comparison: decodifica la respuesta del
-- microservicio y le aplica el mapeo puro. Aquí el par decode + ensamblado
-- importa __más__ que en Historical: el criterio del área vive precisamente en
-- que el coche sin vuelta __decodifique__ (@.:?@) para que el @Context@ decida con
-- 'comparable'. Probar 'assembleComparison' sobre un
-- 'RawComparison' construido a mano no cubriría eso.
comparisonOf :: ByteString -> LapComparison
comparisonOf = assembleComparison . decodeComparison

decodeComparison :: ByteString -> RawComparison
decodeComparison raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

-- | Espejo de 'comparisonOf' para el área Drivers. El par importa por la misma razón
-- que en Comparison: el criterio del área vive en que la sesión sin parrilla
-- __decodifique__ como @[]@ para que el @Context@ la trate como fallo, y en que
-- el equipo ausente (@.:? … .!= \"\"@) no tumbe la lista entera.
driversOf :: ByteString -> [DriverEntry]
driversOf = assembleDrivers . decodeDrivers

-- | Espejo de 'driversOf' para el área TyreStrategy, con __dos__ fixtures en vez
-- de uno: 'assembleStints' es la única función pura del repo que cruza dos
-- respuestas, así que el par decode + ensamblado hay que cerrarlo por los dos
-- lados. Que el fallo de un fixture aborte (mismo criterio que 'decodeRoot') es lo
-- que hace visible la regresión que esta suite existe para impedir: con
-- @o .: \"compound\"@ el fixture del nulo __no decodifica__, y degradarlo a @[]@
-- pondría verde el caso por la razón contraria a la que se está probando.
stintsOf :: ByteString -> ByteString -> [TyreStint]
stintsOf grid stints = assembleStints (decodeOf1Drivers grid) (decodeStints stints)

-- | Un stint como lo deja 'assembleStints': piloto, número, compuesto, inicio y fin;
-- las vueltas, de la de inicio a la de fin incluidas; edad 0; nuevo y mismo juego sin
-- decir.
openF1Stint :: T.Text -> T.Text -> T.Text -> Int -> Int -> TyreStint
openF1Stint driver car compound start end = TyreStint
  { tsDriver   = driver
  , tsCar      = car
  , tsCompound = compound
  , tsStartLap = start
  , tsEndLap   = end
  , tsLaps     = end - start + 1
  , tsAge      = 0
  , tsNew      = Nothing
  , tsSameSet  = Nothing
  }

decodeOf1Drivers :: ByteString -> [Of1Driver]
decodeOf1Drivers raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

-- | Contrafigura de 'decodeOf1Drivers' para el @describe@ de 'Of1Driver': devuelve
-- el 'Either' en vez de abortar, porque ahí el fallo del decode __es__ lo que se
-- prueba. Las dos conviven a propósito: para 'stintsOf' y 'rowsOf' la parrilla es
-- un supuesto y un fixture roto es error del test; aquí es el sujeto.
tryOf1Drivers :: ByteString -> Either String [Of1Driver]
tryOf1Drivers = eitherDecodeStrict

-- | Espejo de 'tryOf1Drivers' para la tabla del feed, y por el mismo motivo: lo que
-- se prueba aquí incluye __que un fixture no decodifique__, así que abortar ante el
-- 'Left' pondría verde el caso por la razón contraria.
tryFeedRows :: ByteString -> Either String [FeedRow]
tryFeedRows = eitherDecodeStrict

-- | Los dos espejos para las respuestas que nombran la sesión en OpenF1. Mismo
-- motivo que los anteriores: sus ramas negativas son parte de lo que se prueba.
tryOf1Sessions :: ByteString -> Either String [Of1Session]
tryOf1Sessions = eitherDecodeStrict

tryOf1Meetings :: ByteString -> Either String [Of1Meeting]
tryOf1Meetings = eitherDecodeStrict

decodeStints :: ByteString -> [Of1Stint]
decodeStints raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

-- | Espejo de 'stintsOf' para el área Live, con __cinco__ fixtures: 'assembleRows'
-- es la función del repo que más respuestas cruza. El criterio de abortar ante un
-- fixture no decodificable es el mismo de 'stintsOf' y por la misma razón, que aquí
-- se cobra dos veces: con @o .: \"gap_to_leader\"@ el fixture de la clave ausente
-- __no decodifica__, y con @o .: \"dnf\"@ tampoco el de las banderas ausentes.
-- Degradar cualquiera de los dos a @[]@ pondría verde el caso por la razón
-- contraria a la que se prueba.
rowsOf
  :: ByteString  -- ^ @\/drivers@
  -> ByteString  -- ^ @\/position@
  -> ByteString  -- ^ @\/intervals@
  -> ByteString  -- ^ @\/laps@
  -> ByteString  -- ^ @\/session_result@
  -> [LiveTimingRow]
rowsOf grid positions intervals laps results =
  assembleRows
    (decodeOf1Drivers grid)
    (decodePositions positions)
    (decodeIntervals intervals)
    (decodeLaps laps)
    (decodeResults results)

decodePositions :: ByteString -> [Of1Position]
decodePositions raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

decodeIntervals :: ByteString -> [Of1Interval]
decodeIntervals raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

decodeLaps :: ByteString -> [Of1Lap]
decodeLaps raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

decodeResults :: ByteString -> [Of1Result]
decodeResults raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

-- | El acrónimo que la parrilla de respaldo le da a un número de coche, o
-- 'Nothing' si ese coche no está en ella. Une los dos dummies de FastF1 sin que
-- ninguno de los dos módulos tenga que conocer al otro.
codeOfCar :: T.Text -> Maybe T.Text
codeOfCar number =
  case filter ((== number) . deNumber) Drivers.dummy of
    (entry : _) -> Just (deCode entry)
    []          -> Nothing

decodeDrivers :: ByteString -> [RawDriver]
decodeDrivers raw =
  either (error . ("fixture no decodificable: " <>)) id (eitherDecodeStrict raw)

-- * Fixtures

-- | Envoltura de Ergast (@MRData.StandingsTable.StandingsLists[0]@) alrededor del
-- cuerpo interesante de cada caso. Se declara una sola vez para que los fixtures
-- muestren solo lo que están probando.
-- | Un solo piloto con los campos de puesto que se le pasen (vacío: ninguno). Es
-- HUL con sus 7 puntos de la ronda 16, el primero de los tres empatados.
withPosition :: ByteString -> ByteString
withPosition fields =
  envelope $
    ",\"DriverStandings\":[{"
      <> fields
      <> (if fields == "" then "" else ",")
      <> "\"points\":\"7\",\"wins\":\"0\",\"Driver\":\
         \{\"driverId\":\"hulkenberg\",\"code\":\"HUL\",\
         \\"givenName\":\"Nico\",\"familyName\":\"H\\u00fclkenberg\"}}]"

envelope :: ByteString -> ByteString
envelope body =
  "{\"MRData\":{\"StandingsTable\":{\"StandingsLists\":\
  \[{\"season\":\"2026\",\"round\":\"13\""
    <> body
    <> "}]}}}"

driverStandings :: ByteString
driverStandings =
  envelope $
    ",\"DriverStandings\":["
      <> "{\"position\":\"1\",\"points\":\"393\",\"wins\":\"9\",\"Driver\":\
         \{\"driverId\":\"max_verstappen\",\"code\":\"VER\",\
         \\"givenName\":\"Max\",\"familyName\":\"Verstappen\"}},"
      <> "{\"position\":\"2\",\"points\":\"331\",\"wins\":\"3\",\"Driver\":\
         \{\"driverId\":\"norris\",\"code\":\"NOR\",\
         \\"givenName\":\"Lando\",\"familyName\":\"Norris\"}}"
      <> "]"

constructorStandings :: ByteString
constructorStandings =
  envelope $
    ",\"ConstructorStandings\":["
      <> "{\"position\":\"1\",\"points\":\"712\",\"wins\":\"12\",\"Constructor\":\
         \{\"constructorId\":\"red_bull\",\"name\":\"Red Bull\"}},"
      <> "{\"position\":\"2\",\"points\":\"640\",\"wins\":\"9\",\"Constructor\":\
         \{\"constructorId\":\"mclaren\",\"name\":\"McLaren\"}}"
      <> "]"

-- | @points@ no parseable con @wins@ bueno: desde 2026-08-24 cae la entrada
-- entera. La métrica obligatoria no tiene dónde degradar cuando la fila es la
-- entidad y no el KPI.
unparseablePoints :: ByteString
unparseablePoints =
  envelope $
    ",\"DriverStandings\":[{\"position\":\"5\",\"points\":\"n/a\",\"wins\":\"4\",\
    \\"Driver\":{\"driverId\":\"hamilton\",\"code\":\"HAM\",\
    \\"givenName\":\"Lewis\",\"familyName\":\"Hamilton\"}}]"

-- | El caso simétrico del anterior y el que justifica el 'Maybe' de @hsWins@:
-- @wins@ no parseable no se lleva por delante los puntos del piloto.
unparseableWins :: ByteString
unparseableWins =
  envelope $
    ",\"DriverStandings\":[{\"position\":\"5\",\"points\":\"183\",\"wins\":\"n/a\",\
    \\"Driver\":{\"driverId\":\"hamilton\",\"code\":\"HAM\",\
    \\"givenName\":\"Lewis\",\"familyName\":\"Hamilton\"}}]"

-- | Piloto sin @code@ — el caso que tumbaba la lista completa antes del hardening
-- del 2026-07-30.
driverWithoutCode :: ByteString
driverWithoutCode =
  envelope $
    ",\"DriverStandings\":[{\"position\":\"18\",\"points\":\"12\",\"wins\":\"0\",\
    \\"Driver\":{\"driverId\":\"bortoleto\",\
    \\"givenName\":\"Gabriel\",\"familyName\":\"Bortoleto\"}}]"

-- | Entrada sin @wins@: el campo opcional degrada a 'Nothing' en su columna, no a
-- cero filas.
driverWithoutWins :: ByteString
driverWithoutWins =
  envelope $
    ",\"DriverStandings\":[{\"position\":\"9\",\"points\":\"24\",\
    \\"Driver\":{\"driverId\":\"alonso\",\"code\":\"ALO\",\
    \\"givenName\":\"Fernando\",\"familyName\":\"Alonso\"}}]"

-- | @StandingsList@ sin ninguna de las dos claves: decodifica (ambas son @.:?@ con
-- defecto @[]@ desde el 2026-07-29) y aplana a @[]@. Con @.:@ esto habría lanzado
-- un fallo de parseo y el 'Handler.Historical.Context' degradaría a lo guardado o al error.
standingsListWithoutKeys :: ByteString
standingsListWithoutKeys = envelope ""

-- | Un arreglo JSON vacío: la respuesta de una fuente que no tiene nada publicado.
emptyArray :: ByteString
emptyArray = "[]"

-- | Recorte de @GET \/fastf1\/comparison\/{session_key}?drivers=16,1&samples=…@:
-- __un objeto__ con los coches en el orden pedido, la referencia primero. La
-- traza y las fronteras del primero están recortadas a mano; el segundo llega sin
-- ellas, como con @samples=0@.
comparisonObject :: ByteString
comparisonObject =
  "{\"lcSamples\":2,\"lcEntries\":[\
  \{\"ceCar\":\"16\",\"ceDriver\":\"LEC\",\"ceLap\":\"1:29.512\",\"cePart\":\"Q3\",\
  \\"ceSectors\":[29.0,31.0,29.512],\"ceFrontiers\":[1210.5,2650.25],\
  \\"ceTrace\":[{\"ctTime\":0.0,\"ctDistance\":0.0,\"ctSpeed\":287.0,\"ctThrottle\":1.0,\"ctBrake\":0.0},\
  \{\"ctTime\":89.512,\"ctDistance\":5100.0,\"ctSpeed\":301.0,\"ctThrottle\":1.0,\"ctBrake\":0.0}]},\
  \{\"ceCar\":\"1\",\"ceDriver\":\"NOR\",\"ceLap\":\"1:29.345\",\"cePart\":\"Q3\",\
  \\"ceSectors\":[29.048,30.871,29.426],\"ceFrontiers\":null,\"ceTrace\":[]}]}"

-- | Un coche sin vuelta (la referencia), tal como lo emite el servicio: los
-- sectores a @null@ y el tiempo vacío, y el otro coche entero.
comparisonWithoutLap :: ByteString
comparisonWithoutLap =
  "{\"lcSamples\":0,\"lcEntries\":[\
  \{\"ceCar\":\"16\",\"ceDriver\":\"LEC\",\"ceLap\":\"\",\"cePart\":null,\
  \\"ceSectors\":null,\"ceFrontiers\":null,\"ceTrace\":[]},\
  \{\"ceCar\":\"1\",\"ceDriver\":\"NOR\",\"ceLap\":\"1:29.345\",\"cePart\":null,\
  \\"ceSectors\":[29.048,30.871,29.426],\"ceFrontiers\":null,\"ceTrace\":[]}]}"

-- | Ningún coche con vuelta, y las claves opcionales __ausentes__ y no a @null@:
-- tiene que decodificar para que sea 'comparable' quien la descarte, y no una
-- excepción de parseo.
comparisonWithoutLaps :: ByteString
comparisonWithoutLaps =
  "{\"lcEntries\":[{\"ceCar\":\"16\",\"ceDriver\":\"LEC\"},{\"ceCar\":\"1\",\"ceDriver\":\"NOR\"}]}"

-- | Con trazas y la telemetría de la sesión incompleta: el microservicio añade
-- @lcTelemetry@, con la cobertura y la hora UTC de volver a pedirla.
comparisonWithGap :: ByteString
comparisonWithGap =
  "{\"lcSamples\":100,\"lcEntries\":[],\
  \\"lcTelemetry\":{\"coverage\":0.0421,\"retryAt\":\"2026-11-07T00:40:05Z\"}}"

-- | México 2026 (@2026-19-R@), con el archivo de F1 cortado: el microservicio añade
-- @lcCut@ con la vuelta en que acaba y las de su resultado (medido en la sesión 160).
comparisonCut :: ByteString
comparisonCut = "{\"lcSamples\":0,\"lcEntries\":[],\"lcCut\":{\"lastLap\":56,\"laps\":71}}"

-- | Cortada sin saber cuántas tuvo: @laps@ nulo.
comparisonCutUnknown :: ByteString
comparisonCutUnknown = "{\"lcSamples\":0,\"lcEntries\":[],\"lcCut\":{\"lastLap\":23,\"laps\":null}}"

-- | Recorte de @GET \/fastf1\/drivers\/{session_key}@ — los tres primeros coches
-- de la parrilla real de la sesión del 2026-08-06, en el orden que los da
-- FastF1. Ese orden (1, 3, 16, …) no es el numérico ni el del campeonato: en una
-- carrera cargada es el de clasificación, y es lo que el mapeo tiene que
-- preservar.
driverGrid :: ByteString
driverGrid =
  "[{\"deNumber\":\"1\",\"deCode\":\"NOR\",\"deTeam\":\"McLaren\"},\
  \{\"deNumber\":\"3\",\"deCode\":\"VER\",\"deTeam\":\"Red Bull Racing\"},\
  \{\"deNumber\":\"16\",\"deCode\":\"LEC\",\"deTeam\":\"Ferrari\"}]"

-- | Un coche cuyo acrónimo FastF1 no resuelve: @_driver_label@ cae al número y
-- el equipo sale vacío. No se dio en la parrilla del 2026-08-06 —los 22
-- resolvieron—, pero es el caso que el fallback existe para cubrir, y el que
-- decide si el mapeo filtra o deja pasar.
gridWithUnresolvedCode :: ByteString
gridWithUnresolvedCode =
  "[{\"deNumber\":\"1\",\"deCode\":\"NOR\",\"deTeam\":\"McLaren\"},\
  \{\"deNumber\":\"44\",\"deCode\":\"44\",\"deTeam\":\"\"}]"

-- | La respuesta de un microservicio __anterior__ al equipo: sin @deTeam@.
-- El servicio corre en un @venv@ arrancado a mano y no se despliega con el backend
-- (2026-07-31), así que un @uvicorn@ viejo en pie emite
-- exactamente esto. Con @.:@ tumbaría la lista completa y la parrilla entera
-- caería al dummy en silencio.
gridWithoutTeam :: ByteString
gridWithoutTeam =
  "[{\"deNumber\":\"1\",\"deCode\":\"NOR\"},\
  \{\"deNumber\":\"16\",\"deCode\":\"LEC\"}]"

-- | Recorte de @GET \/drivers@ de __OpenF1__ (no de FastF1: es el otro
-- @\/drivers@, y de ahí el nombre) para la sesión 11353, con los dos coches que
-- los fixtures de stints usan. Lleva @broadcast_name@ y @team_colour@ a propósito,
-- que 'Of1Driver' no modela: la respuesta real trae once claves y el decode tiene
-- que ignorar las ocho que no consume.
openF1Grid :: ByteString
openF1Grid =
  "[{\"driver_number\":1,\"name_acronym\":\"NOR\",\"team_name\":\"McLaren\",\
  \\"broadcast_name\":\"L NORRIS\",\"team_colour\":\"F47600\"},\
  \{\"driver_number\":16,\"name_acronym\":\"LEC\",\"team_name\":\"Ferrari\",\
  \\"broadcast_name\":\"C LECLERC\",\"team_colour\":\"ED1131\"}]"

-- | Las dos filas que salen de 'openF1Grid' con 'positionArray', 'intervalArray' y
-- 'lapArray', las dos 'Running'.
openF1Lec, openF1Nor :: LiveTimingRow
openF1Lec = emptyLiveRow
  { ltPosition = 1, ltCar = "16", ltDriver = "LEC", ltTeam = "Ferrari", ltGap = "LEADER", ltInterval = "-"
  , ltLastLap = "1:15.265", ltBestLap = "1:15.265" }
openF1Nor = emptyLiveRow
  { ltPosition = 2, ltCar = "1", ltDriver = "NOR", ltTeam = "McLaren", ltGap = "+2.310", ltInterval = "+2.310"
  , ltLastLap = "1:16.001", ltBestLap = "1:16.001" }

-- | La tabla tal cual la emite @GET \/fastf1\/live@: ocho claves por fila, con el
-- líder ya marcado y el estado como el nombre del constructor.
feedTable :: ByteString
feedTable =
  "[{\"ltPosition\":1,\"ltCar\":\"3\",\"ltDriver\":\"VER\",\"ltTeam\":\"Red Bull\",\
  \\"ltGap\":\"LEADER\",\"ltInterval\":\"-\",\"ltLastLap\":\"1:29.345\",\
  \\"ltStatus\":\"Running\"},\
  \{\"ltPosition\":2,\"ltCar\":\"16\",\"ltDriver\":\"LEC\",\"ltTeam\":\"Ferrari\",\
  \\"ltGap\":\"+1.234\",\"ltInterval\":\"+1.234\",\"ltLastLap\":\"1:29.512\",\
  \\"ltStatus\":\"Dnf\"}]"

-- | Tres filas en orden 3-1-2. No es una forma que el microservicio emita hoy —ya
-- ordena—: ancla que el orden de la tabla lo decide este lado.
feedTableUnordered :: ByteString
feedTableUnordered =
  "[{\"ltPosition\":3,\"ltDriver\":\"NOR\"},\
  \{\"ltPosition\":1,\"ltDriver\":\"VER\"},\
  \{\"ltPosition\":2,\"ltDriver\":\"LEC\"}]"

-- | Los sectores de una vuelta de 1:35.757 y de una de 1:36.000.
lapA, lapB :: [T.Text]
lapA = ["34.379", "46.499", "14.879"]
lapB = ["34.500", "46.600", "14.900"]

-- | Una fila del feed de LEC: su última vuelta con sus sectores, su mejor y las de
-- cada parte.
sectorRow :: T.Text -> [T.Text] -> T.Text -> [T.Text] -> FeedRow
sectorRow lastLap sectors best parts =
  FeedRow
    { frPosition = 1, frCar = "16", frDriver = "LEC", frTeam = "", frGap = "", frInterval = ""
    , frLastLap = lastLap, frStatus = "Running", frBestLap = best, frPartBestLap = ""
    , frPartBests = parts, frKnockedOut = False, frCutoff = False, frLastSectors = sectors
    , frSectorMarks = [], frSectorBests = []
    }

sectorSession :: FeedSession
sectorSession = either error id (trySession feedSessionMalaysiaQuali)

-- | Las filas que se sirven tras una serie de fotos de la misma sesión: las de la
-- última, con lo guardado de todas.
servedAfter :: [[FeedRow]] -> [LiveTimingRow]
servedAfter photos =
  liveRows (withLapSectors memory (LiveTable Nothing (feedRows (last photos)) [] NextUnknown Nothing))
  where
    memory = foldl' (\m rows -> rememberSectors (FeedLive (Just sectorSession) rows []) m) emptySectorMemory photos

bestSectorsAfter :: [[FeedRow]] -> [[T.Text]]
bestSectorsAfter = map ltBestSectors . servedAfter

lastSectorsAfter :: [[FeedRow]] -> [[T.Text]]
lastSectorsAfter = map ltLastSectors . servedAfter

-- | Lo mínimo que una fila puede traer sin dejar de ser fila.
feedTableMinimal :: ByteString
feedTableMinimal = "[{\"ltPosition\":4,\"ltDriver\":\"ANT\"}]"

feedTableWithoutPosition :: ByteString
feedTableWithoutPosition =
  "[{\"ltPosition\":1,\"ltDriver\":\"VER\"},{\"ltDriver\":\"LEC\"}]"

feedTableWithoutDriver :: ByteString
feedTableWithoutDriver =
  "[{\"ltPosition\":1,\"ltDriver\":\"VER\"},{\"ltPosition\":2}]"

trySession :: ByteString -> Either String FeedSession
trySession = eitherDecodeStrict

tryLive :: ByteString -> Either String FeedLive
tryLive = eitherDecodeStrict

-- La respuesta completa de @GET /fastf1/live@: las dos mitades de la MISMA foto.
feedLiveFull :: ByteString
feedLiveFull =
  "{\"session\":" <> feedSessionRace <> ",\"rows\":" <> feedTable <> "}"

-- El feed contesta pero no anuncia sesión. No se ha observado en ninguna de las
-- dos grabaciones; el cable tiene que poder decirlo igual.
feedLiveWithoutSession :: ByteString
feedLiveWithoutSession = "{\"session\":null,\"rows\":" <> feedTable <> "}"

-- 'feedLiveFull' con los stints, que el microservicio manda en la misma foto.
feedLiveWithStints :: ByteString
feedLiveWithStints =
  "{\"session\":" <> feedSessionRace <> ",\"rows\":" <> feedTable
    <> ",\"stints\":[" <> feedStintBor <> "]}"

feedLiveSessionAbsent :: ByteString
feedLiveSessionAbsent = "{\"rows\":" <> feedTable <> "}"

-- Ninguna sesión rodando: es la señal con la que la escalera baja a OpenF1.
feedLiveEmpty :: ByteString
feedLiveEmpty = "{\"session\":null,\"rows\":[]}"

-- Un contrato roto, que NO es lo mismo que una tabla vacía.
feedLiveRowsAbsent :: ByteString
feedLiveRowsAbsent = "{\"session\":" <> feedSessionRace <> "}"

-- Una sesión ya finalizada que aun así llega con su tabla: es lo que el feed sirvió
-- durante horas tras la bandera, y lo que hace falta para ejercitar ese caso.
-- El estado sale de la clasificación 11365 y es el REAL; medidos sobre la grabación
-- de la carrera, los cuatro mensajes de `SessionInfo` dan `Inactive`, `Started`,
-- `Finalised` y `Finalised` — o sea que el campo repite, y por eso lo que se lee es
-- un estado y no una transición.
feedLiveFinalised :: ByteString
feedLiveFinalised =
  "{\"session\":" <> feedSessionQualy <> ",\"rows\":" <> feedTable <> "}"

-- | 'feedTable' ya mapeada. El líder llega con @\"LEADER\"@ y @\"-\"@ puestos por el
-- microservicio, y el segundo con su abandono.
feedRowsFixture :: [LiveTimingRow]
feedRowsFixture =
  [ emptyLiveRow
      { ltPosition = 1, ltCar = "3", ltDriver = "VER", ltTeam = "Red Bull", ltGap = "LEADER"
      , ltInterval = "-", ltLastLap = "1:29.345" }
  , emptyLiveRow
      { ltPosition = 2, ltCar = "16", ltDriver = "LEC", ltTeam = "Ferrari", ltGap = "+1.234"
      , ltInterval = "+1.234", ltLastLap = "1:29.512", ltStatus = Dnf }
  ]

-- El instante en que se sirve la sesión de carrera: media hora después de que el
-- feed publicara su reloj (13:04:05), para que la resta dé un número que se puede
-- comprobar a mano. 13:34:05 UTC = 48845 s.
raceServedAt :: UTCTime
raceServedAt = UTCTime (fromGregorian 2026 9 13) 48845

-- Servir al día siguiente no es un caso rebuscado: el feed no calla al acabar la
-- sesión (2026-09-13 (b)) y sigue devolviendo su última foto indefinidamente.
dayAfterRace :: UTCTime
dayAfterRace = UTCTime (fromGregorian 2026 9 14) 48845

-- La sesión de la carrera 11369 tal como el microservicio la entregaría: los
-- campos de identidad salen del tema de información de sesión y el reloj del suyo,
-- con los valores REALES de la grabación —el reloj se publicó a las 13:04:05 con
-- 01:59:59 por delante, y no se volvió a publicar en toda la carrera—.
feedSessionRace :: ByteString
feedSessionRace =
  "{\"siType\":\"Race\",\"siName\":\"Race\",\
  \\"siMeeting\":\"Spanish Grand Prix\",\"siCircuit\":\"Madring\",\
  \\"siState\":\"Started\",\
  \\"siCurrentLap\":12,\"siTotalLaps\":57,\
  \\"siClockUtc\":\"2026-09-13T13:04:05.01Z\",\
  \\"siClockRemaining\":\"01:59:59\",\"siClockRunning\":true}"

-- La clasificación 11365, que no publica vueltas.
feedSessionQualy :: ByteString
feedSessionQualy =
  "{\"siType\":\"Qualifying\",\"siName\":\"Qualifying\",\
  \\"siMeeting\":\"Spanish Grand Prix\",\"siCircuit\":\"Madring\",\
  \\"siState\":\"Finalised\"}"

-- Un estado que el feed no ha emitido en ninguna de las dos grabaciones. Existe
-- para comprobar que llega hasta el otro lado con su texto y no como un hueco.
feedSessionAborted :: ByteString
feedSessionAborted = "{\"siState\":\"Aborted\"}"

feedSessionLapNoTotal :: ByteString
feedSessionLapNoTotal = "{\"siCurrentLap\":12}"

-- La foto inicial de la carrera, con el reloj aún parado en las dos horas.
feedSessionFrozen :: ByteString
feedSessionFrozen =
  "{\"siClockUtc\":\"2026-09-13T12:58:15.4797492Z\",\
  \\"siClockRemaining\":\"02:00:00\",\"siClockRunning\":false}"

-- Sin la marca: la forma de los dos mensajes que el feed mandó al arrancar un
-- segmento de la clasificación, con el reloj todavía quieto.
feedSessionNoMark :: ByteString
feedSessionNoMark =
  "{\"siClockUtc\":\"2026-09-12T14:24:00.04Z\",\"siClockRemaining\":\"15:00\"}"

feedSessionRunningNoUtc :: ByteString
feedSessionRunningNoUtc =
  "{\"siClockRemaining\":\"01:59:59\",\"siClockRunning\":true}"

feedSessionUtcOnly :: ByteString
feedSessionUtcOnly = "{\"siClockUtc\":\"2026-09-13T13:04:05.01Z\"}"

-- | 'openF1Grid' sin @team_name@ en el segundo coche. Espejo de 'gridWithoutTeam'
-- para el otro @\/drivers@, y con el mismo desenlace: el equipo es decoración y la
-- lista sobrevive.
openF1GridWithoutTeam :: ByteString
openF1GridWithoutTeam =
  "[{\"driver_number\":1,\"name_acronym\":\"NOR\",\"team_name\":\"McLaren\"},\
  \{\"driver_number\":16,\"name_acronym\":\"LEC\"}]"

-- | 'openF1Grid' con @team_name@ a @null@ en el segundo coche: la forma con la que
-- OpenF1 respondió ~3 h tras la carrera de México (@$[16]@).
openF1GridTeamNull :: ByteString
openF1GridTeamNull =
  "[{\"driver_number\":1,\"name_acronym\":\"NOR\",\"team_name\":\"McLaren\"},\
  \{\"driver_number\":16,\"name_acronym\":\"LEC\",\"team_name\":null}]"

-- | 'openF1Grid' sin @name_acronym@ en el segundo coche: sin él la fila no se puede
-- etiquetar.
openF1GridWithoutAcronym :: ByteString
openF1GridWithoutAcronym =
  "[{\"driver_number\":1,\"name_acronym\":\"NOR\",\"team_name\":\"McLaren\"},\
  \{\"driver_number\":16,\"team_name\":\"Ferrari\"}]"

-- | 'openF1Grid' con @driver_number@ como cadena. No es una forma que OpenF1 emita:
-- es la del __otro__ @\/drivers@, el de FastF1, que publica el número como texto
-- (ver 'driverGrid'). Los dos servicios discrepan en el tipo del mismo concepto, y
-- este fixture ancla que confundirlos no pase por bueno.
openF1GridNumberAsText :: ByteString
openF1GridNumberAsText =
  "[{\"driver_number\":\"1\",\"name_acronym\":\"NOR\",\"team_name\":\"McLaren\"}]"

-- | Un servidor HTTP en un puerto libre de 127.0.0.1 que contesta a cada conexión con
-- @status@ y la cierra, y cuántas conexiones lleva.
statusServer :: ByteString -> (Int -> MVar Int -> IO a) -> IO a
statusServer status act =
  bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
    Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.listen s 8
    p <- Socket.socketPort s
    hits <- newMVar 0
    let answer = do
          (c, _) <- Socket.accept s
          _ <- SocketBS.recv c 4096
          takeMVar hits >>= putMVar hits . (+ 1)
          SocketBS.sendAll c ("HTTP/1.1 " <> status <> "\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
          Socket.close c
          answer
    _ <- forkIO (() <$ (try answer :: IO (Either SomeException ())))
    act (fromIntegral p) hits

-- | Como 'statusServer', pero la conexión @n@ (desde 1) contesta @504@ si @every > 0@ y
-- @n@ es múltiplo de @every@, y si no calla 2 s y cierra: con @0@ todas callan; con @1@
-- todas dan @504@.
mixedServer :: Int -> (Int -> MVar Int -> IO a) -> IO a
mixedServer every act =
  bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
    Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.listen s 16
    p <- Socket.socketPort s
    hits <- newMVar 0
    let answer = do
          (c, _) <- Socket.accept s
          n <- takeMVar hits >>= \k -> putMVar hits (k + 1) >> pure (k + 1)
          _ <- forkIO $ do
            _ <- SocketBS.recv c 4096
            if every > 0 && n `mod` every == 0
              then SocketBS.sendAll c "HTTP/1.1 504 Gateway Timeout\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
              else threadDelay 2000000
            Socket.close c
          answer
    _ <- forkIO (() <$ (try answer :: IO (Either SomeException ())))
    act (fromIntegral p) hits

-- | Un directorio del tiempo que todavía no existe, dentro de uno temporal que se borra
-- al acabar.
withWeatherDir :: (FilePath -> IO a) -> IO a
withWeatherDir act = do
  tmp <- getTemporaryDirectory
  stamp <- getCurrentTime
  let base = tmp </> ("dashboardF1-tiempo-" <> show (utctDayTime stamp))
  bracket (base <$ createDirectory base) removePathForcibly (act . (</> "tiempo"))

-- | Un socket Unix abstracto (sin fichero) que escucha y nunca contesta, y la 'Config' que
-- habla con él con el techo de la configuración en 1 s.
silentService :: (Config -> IO a) -> IO a
silentService act =
  bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
    let name = "\0dashboardF1-backend-test-silencio"
    Socket.bind s (Socket.SockAddrUnix name)
    Socket.listen s 4
    brake <- newMVar []
    act Config
      { cfgPort = 0, cfgStaticDir = "", cfgTelemetryHost = "127.0.0.1", cfgTelemetryPort = 0
      , cfgTelemetrySocket = Just name, cfgTelemetryTimeout = 1, cfgPublicApiTimeout = 1
      , cfgOpenF1Log = False, cfgOpenF1Brake = brake, cfgWeatherDir = ""
      }

-- | La hora de arranque prevista de la carrera 11369, tal como OpenF1 la publica.
raceStartsAt :: UTCTime
raceStartsAt = UTCTime (fromGregorian 2026 9 13) (13 * 3600)

-- | La hora de fin __prevista__ de la misma carrera: dos horas justas después. La
-- real fue trece minutos antes, y esa diferencia es la que obliga a 'endMargin'.
raceEndsAt :: UTCTime
raceEndsAt = UTCTime (fromGregorian 2026 9 13) (15 * 3600)

-- | El Sprint de Singapur, del calendario real medido el 2026-09-17: el 10 de
-- octubre de 09:00 a 10:00 UTC, con la clasificación siguiente a las 13:00.
--
-- __Es el caso que decidió que el margen lo eligiera el nombre y no el tipo:__ su
-- @session_type@ es @\"Race\"@ igual que el de la carrera larga, y dura la mitad.
sprintStartsAt :: UTCTime
sprintStartsAt = UTCTime (fromGregorian 2026 10 10) (9 * 3600)

sprintEndsAt :: UTCTime
sprintEndsAt = UTCTime (fromGregorian 2026 10 10) (10 * 3600)

-- | Una sesión del calendario armada a mano, con el tipo y el nombre a la vista.
--
-- __El tipo entra aunque 'endMargin' no lo mire__, y es a propósito: los casos del
-- Sprint existen para enseñar que el tipo dice @\"Race\"@ y aun así el margen es el
-- corto. Con el tipo escondido en el helper no se vería.
--
-- La clave del gran premio es la de España, que los casos del margen no miran.
scheduled :: T.Text -> T.Text -> UTCTime -> UTCTime -> Of1Session
scheduled sType name start end = Of1Session sType name 1294 start end Nothing Nothing

-- | Las dos primeras sesiones de Bakú y los instantes que rodean a la primera,
-- tomados del calendario real el 2026-09-15: P1 el 24 a las 08:30 UTC y P2 el mismo
-- día a las 12:00.
--
-- __Se usan horas reales y no redondas inventadas__ para que los casos de la
-- ventana hablen del calendario que el backend va a leer. Con el margen de 15 min,
-- P1 abre a las 08:15 y P2 a las 11:45, y los instantes de abajo caen a cada lado
-- de esas dos fronteras.
bakuP1, bakuP2 :: UTCTime
bakuP1 = UTCTime (fromGregorian 2026 9 24) (8 * 3600 + 30 * 60)
bakuP2 = UTCTime (fromGregorian 2026 9 24) (12 * 3600)

-- | Y la hora de fin prevista de P1: 09:30, o sea los 60 min que dura una práctica.
bakuP1End :: UTCTime
bakuP1End = UTCTime (fromGregorian 2026 9 24) (9 * 3600 + 30 * 60)

-- | El fin de semana de Bakú tal como el backend lo guarda: P1 y P2, las dos del
-- gran premio de Azerbaiyán. __P2 va primero__ para que ningún caso de 'upNext'
-- pueda pasar cogiendo la primera de la lista en vez de la más próxima.
bakuWeekend :: [ScheduledSession]
bakuWeekend =
  [ ScheduledSession "Practice 2" 1295 "Azerbaijan Grand Prix" bakuP2 bakuP2End
  , ScheduledSession "Practice 1" 1295 "Azerbaijan Grand Prix" bakuP1 bakuP1End
  ]

bakuP2End :: UTCTime
bakuP2End = UTCTime (fromGregorian 2026 9 24) (13 * 3600)

-- | El mismo, sin nombres de gran premio: lo que queda si @\/meetings@ no contesta.
namelessWeekend :: [ScheduledSession]
namelessWeekend = map (\s -> s {ssGrandPrix = ""}) bakuWeekend

-- | Una sesión enseñándose con ese estado, oído. El gran premio es el de España,
-- o sea __distinto__ del de las sesiones de 'bakuWeekend': así los casos que
-- comparan los dos lados no pasan por coincidencia.
stateOf :: SessionState -> SessionInfo
stateOf = sessionAt "Spanish Grand Prix"

-- | La misma, con el gran premio a la vista: hace falta para el caso que comprueba
-- qué pasa cuando los dos lados hablan del MISMO gran premio.
sessionAt :: T.Text -> SessionState -> SessionInfo
sessionAt gp st = (stateless gp) {siState = Just (StateReading st Heard)}

-- | Y una sin estado ninguno, que es lo que sirve OpenF1 en el borde.
stateless :: T.Text -> SessionInfo
stateless gp = SessionInfo "Race" "Race" gp Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing [] Nothing

-- | 07:00 — hora y cuarto __antes__ de que la ventana de P1 abra.
bakuLongBefore :: UTCTime
bakuLongBefore = UTCTime (fromGregorian 2026 9 24) (7 * 3600)

-- | 08:20 — dentro del margen y aún antes de la hora prevista de P1.
bakuInLead :: UTCTime
bakuInLead = UTCTime (fromGregorian 2026 9 24) (8 * 3600 + 20 * 60)

-- | 09:00 — P1 rodando.
bakuDuringP1 :: UTCTime
bakuDuringP1 = UTCTime (fromGregorian 2026 9 24) (9 * 3600)

-- | 09:25 y 09:26 — el feed dando P1 por finalizada, y repitiéndolo. El segundo
-- existe porque el campo de estado __repite__ (2026-09-14 (k)).
bakuP1Finalised, bakuP1FinalisedAgain :: UTCTime
bakuP1Finalised = UTCTime (fromGregorian 2026 9 24) (9 * 3600 + 25 * 60)
bakuP1FinalisedAgain = UTCTime (fromGregorian 2026 9 24) (9 * 3600 + 26 * 60)

-- | 10:00 — P1 acabada y la ventana de P2 todavía sin abrir.
bakuAfterP1 :: UTCTime
bakuAfterP1 = UTCTime (fromGregorian 2026 9 24) (10 * 3600)

-- | 11:50 — dentro del margen de P2, con la finalización de P1 ya vista.
bakuInLeadP2 :: UTCTime
bakuInLeadP2 = UTCTime (fromGregorian 2026 9 24) (11 * 3600 + 50 * 60)

-- | La P1 de Malasia, el 2 de octubre a las 04:30 UTC, y lo que el feed dijo
-- alrededor (grabado esa noche): la carrera de Bakú por finalizada hasta anunciar
-- la P1 a las 04:16:59. 'malasiaBakuStillShown' es 04:16, aún con Bakú.
malasiaP1, malasiaBakuStillShown, malasiaInLeadP1 :: UTCTime
malasiaP1 = UTCTime (fromGregorian 2026 10 2) (4 * 3600 + 30 * 60)
malasiaBakuStillShown = UTCTime (fromGregorian 2026 10 2) (4 * 3600 + 16 * 60)
malasiaInLeadP1 = UTCTime (fromGregorian 2026 10 2) (4 * 3600 + 20 * 60)

-- | 05:35 y 05:40 — la P1 dada por finalizada, y un instante después.
malasiaP1Finalised, malasiaAfterP1 :: UTCTime
malasiaP1Finalised = UTCTime (fromGregorian 2026 10 2) (5 * 3600 + 35 * 60)
malasiaAfterP1 = UTCTime (fromGregorian 2026 10 2) (5 * 3600 + 40 * 60)

-- | @GET \/sessions?session_key=latest@ __verbatim__, medido el 2026-09-15 con la
-- carrera 11369 como última sesión. Las quince claves son las que OpenF1 emite; el
-- tipo consume tres, y que las otras doce no estorben es contrato del decode.
--
-- __Lleva @date_start@ y @date_end@ a propósito aunque el tipo aún no los lea:__ son
-- los campos con los que se decidirá cuándo mirar el feed, y el fixture tiene que
-- seguir siendo la respuesta entera cuando les llegue el turno.
openF1SessionArray :: ByteString
openF1SessionArray =
  "[{\"session_key\":11369,\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"date_start\":\"2026-09-13T13:00:00+00:00\",\
  \\"date_end\":\"2026-09-13T15:00:00+00:00\",\"meeting_key\":1294,\
  \\"circuit_key\":153,\"circuit_short_name\":\"Madring\",\"country_key\":1,\
  \\"country_code\":\"ESP\",\"country_name\":\"Spain\",\"location\":\"Madrid\",\
  \\"gmt_offset\":\"02:00:00\",\"year\":2026,\"is_cancelled\":false}]"

-- | 'openF1SessionArray' sin @circuit_short_name@, con el resto de obligatorios.
openF1SessionNoCircuit :: ByteString
openF1SessionNoCircuit =
  "[{\"session_key\":11369,\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"date_start\":\"2026-09-13T13:00:00+00:00\",\
  \\"date_end\":\"2026-09-13T15:00:00+00:00\",\"meeting_key\":1294}]"

-- | Una sesión de OpenF1 con el @gmt_offset@ que se le pida, como valor JSON tal cual
-- (un texto va con sus comillas).
withGmtOffset :: ByteString -> ByteString
withGmtOffset off =
  "[{\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"date_start\":\"2026-09-13T13:00:00+00:00\",\
  \\"date_end\":\"2026-09-13T15:00:00+00:00\",\"meeting_key\":1294,\
  \\"gmt_offset\":" <> off <> "}]"

-- | 'openF1SessionArray' sin @session_type@. No hay default semánticamente correcto
-- —una sesión de tipo vacío no existe—, así que tumbar la lista es lo correcto: el
-- fallo sale del 'Handler.Live.Context' como «no se sabe», sin tocar la tabla.
--
-- __Lleva el resto de campos obligatorios__, las dos horas incluidas: sin ellas
-- fallaría también por eso y el caso pasaría por el motivo equivocado.
openF1SessionNoType :: ByteString
openF1SessionNoType =
  "[{\"session_key\":11369,\"session_name\":\"Race\",\"meeting_key\":1294,\
  \\"date_start\":\"2026-09-13T13:00:00+00:00\",\
  \\"date_end\":\"2026-09-13T15:00:00+00:00\"}]"

-- | Y sin @date_start@, que es el campo del que cuelga la ventana entera: sin hora
-- de arranque esa sesión no puede decidir nada, así que tampoco entra a medias.
openF1SessionNoStart :: ByteString
openF1SessionNoStart =
  "[{\"session_key\":11369,\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"meeting_key\":1294,\"date_end\":\"2026-09-13T15:00:00+00:00\"}]"

-- | Y sin @date_end@, que es de lo que cuelga el estado deducido. Va aparte del
-- anterior por lo mismo que aquél va aparte del de tipo: un fixture al que le falten
-- dos campos obligatorios no dice cuál de los dos lo tumbó.
openF1SessionNoEnd :: ByteString
openF1SessionNoEnd =
  "[{\"session_key\":11369,\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"meeting_key\":1294,\"date_start\":\"2026-09-13T13:00:00+00:00\"}]"

-- | @GET \/meetings?meeting_key=1294@ __verbatim__, medido el mismo día. Diecisiete
-- claves, de las que el tipo consume una.
--
-- La eñe del nombre oficial va escapada y no como byte: el valor no lo lee nadie, y
-- un literal 'ByteString' con UTF-8 crudo se trunca por carácter.
openF1MeetingArray :: ByteString
openF1MeetingArray =
  "[{\"meeting_key\":1294,\"meeting_name\":\"Spanish Grand Prix\",\
  \\"meeting_official_name\":\
  \\"FORMULA 1 TAG HEUER GRAN PREMIO DE ESPA\\u00d1A 2026\",\
  \\"location\":\"Madrid\",\"country_key\":1,\"country_code\":\"ESP\",\
  \\"country_name\":\"Spain\",\
  \\"country_flag\":\"https://media.formula1.com/spain-flag.png\",\
  \\"circuit_key\":153,\"circuit_short_name\":\"Madring\",\
  \\"circuit_type\":\"Temporary - Street\",\
  \\"circuit_info_url\":\"https://api.multiviewer.app/api/v1/circuits/153/2026\",\
  \\"circuit_image\":\"https://media.formula1.com/Spain%20carbon.png\",\
  \\"gmt_offset\":\"02:00:00\",\
  \\"date_start\":\"2026-09-11T11:30:00+00:00\",\
  \\"date_end\":\"2026-09-13T15:00:00+00:00\",\"year\":2026,\
  \\"is_cancelled\":false}]"

-- | 'openF1MeetingArray' sin @meeting_name@. __Lleva la clave__, que es el otro
-- campo obligatorio: sin ella el caso pasaría por el motivo equivocado.
openF1MeetingNoName :: ByteString
openF1MeetingNoName = "[{\"meeting_key\":1294,\"location\":\"Madrid\"}]"

-- | Y sin @meeting_key@, que es por donde cada gran premio se junta con sus
-- sesiones. Desde que se piden todos los del año, sin clave no sirve de nada.
openF1MeetingNoKey :: ByteString
openF1MeetingNoKey =
  "[{\"meeting_name\":\"Spanish Grand Prix\",\"location\":\"Madrid\"}]"

-- | Recorte de @GET \/stints@ de OpenF1 (sesión 11353, 2026-08-25): dos stints de
-- cada coche, __intercalados__ para que el orden de salida no pueda venir de
-- conservar el de entrada. Las ocho claves son las que OpenF1 emite; el tipo
-- consume cuatro.
stintArray :: ByteString
stintArray =
  "[" <> stint 1 1 1 2 "\"MEDIUM\""
    <> "," <> stint 16 1 1 2 "\"SOFT\""
    <> "," <> stint 1 2 3 21 "\"SOFT\""
    <> "," <> stint 16 3 22 43 "\"MEDIUM\""
    <> "]"

-- | Los tres stints reales del coche 1 con el compuesto del __segundo__ en
-- @null@. Es el fixture del 2026-08-25: el del medio se omite y los otros dos
-- sobreviven. Con @o .: \"compound\"@ sobre 'Text' no decodifica, que es
-- exactamente lo que hacía degradar @\/api\/tyre-strategy@ entera.
stintWithNullCompound :: ByteString
stintWithNullCompound =
  "[" <> stint 1 1 1 2 "\"MEDIUM\""
    <> "," <> stint 1 2 3 21 "null"
    <> "," <> stint 1 3 22 47 "\"HARD\""
    <> "]"

-- | Tres stints del coche 1; el del medio, con @lap_end@ nulo.
stintWithNullLapEnd :: ByteString
stintWithNullLapEnd =
  "[" <> stint 1 1 1 2 "\"MEDIUM\""
    <> ",{\"meeting_key\":1292,\"session_key\":11353,\"stint_number\":2,\
       \\"driver_number\":1,\"lap_start\":3,\"lap_end\":null,\"compound\":\"SOFT\",\
       \\"tyre_age_at_start\":0}"
    <> "," <> stint 1 3 22 47 "\"HARD\""
    <> "]"

-- | La clave @compound@ __ausente__, no nula. OpenF1 la emite siempre (2268 de
-- 2268 medidos), así que esto protege el decode ante un cambio de contrato: con
-- @.:?@ las dos formas del no-dato entran por la misma rama y ninguna de las dos
-- tumba el arreglo.
stintWithoutCompoundKey :: ByteString
stintWithoutCompoundKey =
  "[{\"meeting_key\":1292,\"session_key\":11353,\"stint_number\":1,\
  \\"driver_number\":1,\"lap_start\":1,\"lap_end\":2,\"tyre_age_at_start\":0}]"

-- | Un stint del coche 1 y otro de un coche que no está en 'openF1Grid'. El 99 no
-- es arbitrario en su forma: un sustituto o un tercer coche en libres produce
-- exactamente esto cuando las dos respuestas no se piden en el mismo instante.
stintOfUnknownDriver :: ByteString
stintOfUnknownDriver =
  "[" <> stint 1 1 1 2 "\"MEDIUM\""
    <> "," <> stint 99 1 1 30 "\"HARD\""
    <> "]"

-- | El segundo stint de BOR en la P2 de Austin (2026-10-23) tal como lo saca
-- @_feed_stints@: vuelve a pista con el mismo juego de medios, usado, con 3 vueltas.
feedStintBor :: ByteString
feedStintBor =
  "{\"tsDriver\":\"BOR\",\"tsCar\":\"5\",\"tsCompound\":\"MEDIUM\",\"tsStartLap\":4,\
  \\"tsEndLap\":6,\"tsLaps\":3,\"tsAge\":3,\"tsNew\":false,\"tsSameSet\":true}"

-- | 'feedStintBor' ya decodificado.
borStint :: TyreStint
borStint = TyreStint
  { tsDriver   = "BOR"
  , tsCar      = "5"
  , tsCompound = "MEDIUM"
  , tsStartLap = 4
  , tsEndLap   = 6
  , tsLaps     = 3
  , tsAge      = 3
  , tsNew      = Just False
  , tsSameSet  = Just True
  }

-- | Un stint de la vuelta de inicio a la de fin con las vueltas del feed (fin − inicio
-- + 1, 0 si el fin va antes), juego de edad 0 y sin nuevo ni mismo juego.
lapsStint :: T.Text -> Int -> Int -> TyreStint
lapsStint compound start end = TyreStint
  { tsDriver   = ""
  , tsCar      = ""
  , tsCompound = compound
  , tsStartLap = start
  , tsEndLap   = end
  , tsLaps     = max 0 (end - start + 1)
  , tsAge      = 0
  , tsNew      = Nothing
  , tsSameSet  = Nothing
  }

carStint :: T.Text -> T.Text -> Int -> Int -> TyreStint
carStint car compound start end = (lapsStint compound start end) {tsCar = car, tsDriver = "#" <> car}

-- | LEC (#16) y COL (#43) como en la P2 de Austin, el #10 y el #9 (0 vueltas) sin fila
-- en la tabla y en ese orden, para que el orden por número no salga de la lista.
stintsP2 :: [TyreStint]
stintsP2 =
  [ carStint "10" "MEDIUM" 1 5
  , carStint "16" "HARD" 1 8, carStint "16" "SOFT" 9 11, carStint "16" "SOFT" 12 30
  , carStint "9" "INTERMEDIATE" 3 2
  , carStint "43" "SOFT" 1 32
  ]

practiceSession :: SessionInfo
practiceSession = (stateless "United States Grand Prix") {siType = "Practice", siName = "Practice 2"}

-- | La tabla fuera de orden y con el #3, que tiene fila y aún no tiene stints.
stintTable :: LiveTable
stintTable = LiveTable (Just practiceSession) rows stintsP2 NextUnknown Nothing
  where
    rows = [ emptyLiveRow {ltPosition = 3, ltCar = "3", ltDriver = "VER"}
           , emptyLiveRow {ltPosition = 1, ltCar = "16", ltDriver = "LEC"}
           , emptyLiveRow {ltPosition = 2, ltCar = "43", ltDriver = "COL"} ]

-- | LEC (#16) como al final de la P3 de Austin: dos juegos nuevos, de 3 y 2 salidas. STR
-- (#18) como en la carrera de Austin en la vuelta 14, con el stint falso de la salida ya
-- en 0 vueltas por el tope. El #3, con fila y sin stints.
setTable :: LiveTable
setTable = LiveTable (Just practiceSession) rows stints NextUnknown Nothing
  where
    rows = [ emptyLiveRow {ltPosition = 1, ltCar = "16", ltDriver = "LEC"}
           , emptyLiveRow {ltPosition = 2, ltCar = "18", ltDriver = "STR"}
           , emptyLiveRow {ltPosition = 3, ltCar = "3", ltDriver = "VER"} ]
    piece car compound start end age new sameSet =
      (carStint car compound start end) {tsAge = age, tsNew = Just new, tsSameSet = Just sameSet}
    stints =
      [ piece "16" "MEDIUM" 1 3 0 True False, piece "16" "MEDIUM" 4 7 3 False True
      , piece "16" "MEDIUM" 8 10 7 False True
      , piece "16" "SOFT" 11 13 0 True False, piece "16" "SOFT" 14 20 3 False True
      , piece "18" "MEDIUM" 1 14 0 True False, piece "18" "MEDIUM" 15 14 0 True True ]

-- | Un stint del coche 1 con @tyre_age_at_start@ 3: el juego usado que 'stint', con su
-- edad 0, no deja escribir.
stintAgedThree :: ByteString
stintAgedThree =
  "[{\"meeting_key\":1292,\"session_key\":11353,\"stint_number\":2,\
  \\"driver_number\":1,\"lap_start\":3,\"lap_end\":21,\"compound\":\"SOFT\",\
  \\"tyre_age_at_start\":3}]"

-- | Dos stints del coche 1, el primero con la edad nula y el segundo sin la clave.
-- Ninguna de las dos formas se ha visto en OpenF1; el nulo del compuesto vivía solo
-- en la sesión en curso, y esto protege igual el decode.
stintWithoutAge :: ByteString
stintWithoutAge =
  "[{\"meeting_key\":1292,\"session_key\":11353,\"stint_number\":1,\
  \\"driver_number\":1,\"lap_start\":1,\"lap_end\":2,\"compound\":\"MEDIUM\",\
  \\"tyre_age_at_start\":null},\
  \{\"meeting_key\":1292,\"session_key\":11353,\"stint_number\":2,\
  \\"driver_number\":1,\"lap_start\":3,\"lap_end\":21,\"compound\":\"SOFT\"}]"

-- | Un objeto de @\/stints@ con las ocho claves de OpenF1. El compuesto entra
-- __ya serializado__ (@\"\\\"SOFT\\\"\"@ o @\"null\"@) porque es el campo cuya
-- forma se está probando: pasarlo como 'Text' impediría escribir el caso del nulo,
-- que es el motivo de este bloque.
stint :: Int -> Int -> Int -> Int -> ByteString -> ByteString
stint number stintNumber lapStart lapEnd compound =
  "{\"meeting_key\":1292,\"session_key\":11353"
    <> ",\"stint_number\":" <> num stintNumber
    <> ",\"driver_number\":" <> num number
    <> ",\"lap_start\":" <> num lapStart
    <> ",\"lap_end\":" <> num lapEnd
    <> ",\"compound\":" <> compound
    <> ",\"tyre_age_at_start\":0}"
  where
    num = BC.pack . show

-- ** Fixtures del área Live
--
-- Los cinco endpoints de 'assembleRows', con la forma real de la sesión 11353
-- medida el 2026-08-27. Los tres primeros son series temporales: llevan __dos__
-- muestras por coche a propósito, para que los casos ejerciten 'latestByDriver' y
-- no solo el cruce. Y la parrilla es 'openF1Grid' (coches 1\/NOR y 16\/LEC), que ya
-- existía para los stints: el coche 16 va en P1 y el 1 en P2 justamente para que
-- el orden de salida no coincida con el de llegada.

-- | Un objeto de @\/position@ con las cinco claves de OpenF1.
position :: Int -> Int -> ByteString -> ByteString
position number pos date =
  "{\"date\":\"" <> date <> "\",\"session_key\":11353"
    <> ",\"driver_number\":" <> BC.pack (show number)
    <> ",\"position\":" <> BC.pack (show pos)
    <> ",\"meeting_key\":1292}"

-- | Un objeto de @\/intervals@ con las seis claves. Gap e intervalo entran __ya
-- serializados__ por el mismo motivo que el compuesto en 'stint': su forma es lo
-- que se prueba, y OpenF1 los emite como número, cadena (@\"+1 LAP\"@) o @null@.
interval :: Int -> ByteString -> ByteString -> ByteString -> ByteString
interval number gap intv date =
  "{\"date\":\"" <> date <> "\",\"session_key\":11353"
    <> ",\"gap_to_leader\":" <> gap
    <> ",\"interval\":" <> intv
    <> ",\"driver_number\":" <> BC.pack (show number)
    <> ",\"meeting_key\":1292}"

-- | Igual que 'interval' pero __sin las dos claves de gap__, que es el fixture del
-- endurecimiento: OpenF1 las emite siempre, así que esta forma no se ha observado y
-- solo se puede construir a mano.
intervalNoGap :: Int -> ByteString -> ByteString
intervalNoGap number date =
  "{\"date\":\"" <> date <> "\",\"session_key\":11353"
    <> ",\"driver_number\":" <> BC.pack (show number)
    <> ",\"meeting_key\":1292}"

-- | Un objeto de @\/laps@ recortado a las claves que 'Of1Lap' consume más
-- @date_start@. La duración entra serializada para poder escribir el @null@ de las
-- out\/in laps, que es la rama del filtro de 'assembleRows'.
lap :: Int -> Int -> ByteString -> ByteString
lap number lapNum duration =
  "{\"meeting_key\":1292,\"session_key\":11353"
    <> ",\"driver_number\":" <> BC.pack (show number)
    <> ",\"lap_number\":" <> BC.pack (show lapNum)
    <> ",\"date_start\":\"2026-08-23T13:03:28.567000+00:00\""
    <> ",\"i1_speed\":290,\"is_pit_out_lap\":false"
    <> ",\"lap_duration\":" <> duration
    <> ",\"st_speed\":208}"

-- | Un objeto de @\/session_result@ con las __diez__ claves reales, de las que
-- 'Of1Result' consume cinco. Lleva los cinco que no modela —@position@ y
-- @gap_to_leader@ entre ellos— porque el decode tiene que ignorarlos: es la misma
-- razón por la que 'openF1Grid' lleva @broadcast_name@.
--
-- @duration@ entra __ya serializado__, por lo mismo que los gaps de 'interval': su
-- forma es lo que se prueba, y OpenF1 la emite como número en prácticas y carrera,
-- como arreglo de tres en Qualy y como @null@ cuando no hay tiempo.
result
  :: Int -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
  -> ByteString
result number pos dnf dns dsq duration =
  "{\"position\":" <> pos
    <> ",\"driver_number\":" <> BC.pack (show number)
    <> ",\"number_of_laps\":72,\"points\":25.0"
    <> ",\"dnf\":" <> dnf
    <> ",\"dns\":" <> dns
    <> ",\"dsq\":" <> dsq
    <> ",\"duration\":" <> duration <> ",\"gap_to_leader\":0"
    <> ",\"meeting_key\":1292,\"session_key\":11353}"

-- | @\/fastf1\/session@ de la carrera de São Paulo 2026 (con el acento, que viaja en
-- UTF-8).
fastF1SessionJson :: T.Text
fastF1SessionJson = "{\"meeting\":\"São Paulo Grand Prix\",\"name\":\"Race\",\"finished\":true}"

-- | Tres vueltas de @\/fastf1\/laps@ con las claves que 'FastF1Lap' consume y una de
-- las que no, más una de un coche que no es un número.
fastF1LapsJson :: ByteString
fastF1LapsJson =
  "[{\"leDriver\":\"NOR\",\"leNumber\":\"1\",\"leLap\":5,\"leTime\":\"1:23.456\",\"leCompound\":\"SOFT\"},\
  \{\"leDriver\":\"HAM\",\"leNumber\":\"44\",\"leLap\":6,\"leTime\":\"\"},\
  \{\"leDriver\":\"x\",\"leNumber\":\"x\",\"leLap\":1,\"leTime\":\"58.0\"},\
  \{\"leDriver\":\"LEC\",\"leNumber\":\"16\",\"leLap\":7,\"leTime\":\"59.5\"}]"

-- | @\/fastf1\/results@ de tres coches, ya ordenada (el 3 delante), con la forma de
-- OpenF1 @\/session_result@: el 1 a 10 s y el 16 a 25,5 s del líder.
fastF1ResultsJson :: ByteString
fastF1ResultsJson =
  "[" <> result 3 "1" "false" "false" "false" "5000.0"
    <> "," <> result 1 "2" "false" "false" "false" "5010.0"
    <> "," <> result 16 "3" "false" "false" "false" "5025.5" <> "]"

-- | Igual que 'result' pero __sin las tres banderas__. Protege el decode ante un
-- cambio de contrato: OpenF1 las emite en las 22 filas medidas.
resultNoFlags :: Int -> ByteString -> ByteString
resultNoFlags number pos =
  "{\"position\":" <> pos
    <> ",\"driver_number\":" <> BC.pack (show number)
    <> ",\"number_of_laps\":72,\"points\":25.0"
    <> ",\"duration\":7484.859,\"gap_to_leader\":0"
    <> ",\"meeting_key\":1292,\"session_key\":11353}"

-- | Dos coches con dos muestras cada uno. La segunda muestra de cada uno es la que
-- gana por @date@, y le da al 16 la P1 y al 1 la P2 — invertidas respecto a la
-- primera, para que un caso que ignore 'latestByDriver' falle en vez de coincidir.
positionArray :: ByteString
positionArray =
  "[" <> position 1 1 "2026-08-23T12:06:50.962000+00:00"
    <> "," <> position 16 2 "2026-08-23T12:06:51.100000+00:00"
    <> "," <> position 1 2 "2026-08-23T13:20:10.000000+00:00"
    <> "," <> position 16 1 "2026-08-23T13:20:11.000000+00:00"
    <> "]"

-- | Solo el coche 16 tiene posición. El 1 está en la parrilla, en @\/intervals@, en
-- @\/laps@ y en la clasificación, así que es la rama de omisión aislada.
positionOfLecOnly :: ByteString
positionOfLecOnly =
  "[" <> position 16 1 "2026-08-23T13:20:11.000000+00:00" <> "]"

-- | Gaps del coche 1 (P2): la última muestra da @+2.310@. El 16 es líder, así que
-- 'assembleRows' le pone @"LEADER"@ y @"-"@ ignorando sus valores — de ahí que sus
-- números sean deliberadamente absurdos.
intervalArray :: ByteString
intervalArray =
  "[" <> interval 1 "0.0" "0.0" "2026-08-23T12:06:46.696000+00:00"
    <> "," <> interval 16 "9.999" "9.999" "2026-08-23T12:06:47.000000+00:00"
    <> "," <> interval 1 "2.31" "2.31" "2026-08-23T13:20:09.000000+00:00"
    <> "," <> interval 16 "0.0" "0.0" "2026-08-23T13:20:10.000000+00:00"
    <> "]"

-- | Los dos campos de gap a @null@ en la última muestra del coche 1. Es la forma
-- que las 6 filas nulas de la 11353 traen, y todas son de abandonos.
intervalWithNullGap :: ByteString
intervalWithNullGap =
  "[" <> interval 1 "2.31" "2.31" "2026-08-23T12:06:46.696000+00:00"
    <> "," <> interval 1 "null" "null" "2026-08-23T13:20:09.000000+00:00"
    <> "," <> interval 16 "0.0" "0.0" "2026-08-23T13:20:10.000000+00:00"
    <> "]"

-- | Las dos claves de gap __ausentes__ en el objeto del coche 1.
intervalWithoutGapKeys :: ByteString
intervalWithoutGapKeys =
  "[" <> intervalNoGap 1 "2026-08-23T13:20:09.000000+00:00"
    <> "," <> interval 16 "0.0" "0.0" "2026-08-23T13:20:10.000000+00:00"
    <> "]"

-- | Dos vueltas cronometradas por coche; gana la de número mayor.
lapArray :: ByteString
lapArray =
  "[" <> lap 1 1 "84.57"
    <> "," <> lap 16 1 "84.9"
    <> "," <> lap 1 2 "76.001"
    <> "," <> lap 16 2 "75.265"
    <> "]"

-- | La última vuelta de cada coche llega con @lap_duration: null@ (una in-lap), así
-- que la buena es la anterior. Sin el filtro de 'assembleRows' los dos mostrarían
-- la raya teniendo tiempo.
lapWithNullDuration :: ByteString
lapWithNullDuration =
  "[" <> lap 1 2 "76.001"
    <> "," <> lap 16 2 "75.265"
    <> "," <> lap 1 3 "null"
    <> "," <> lap 16 3 "null"
    <> "]"

-- | Un 'Of1Result' con solo lo que 'classificationGaps' mira: el coche y su tiempo.
-- Las tres banderas van a 'False' porque esa función no las lee.
timedResult :: Int -> Maybe Double -> Of1Result
timedResult number duration =
  Of1Result
    { orNumber   = number
    , orDnf      = False
    , orDns      = False
    , orDsq      = False
    , orDuration = duration
    }

-- | Un arreglo JSON a partir de sus elementos. 'Data.Aeson.Array' pide un @Vector@,
-- y traerlo aquí haría depender la suite de @vector@ solo por el constructor.
jsonArray :: [Value] -> Value
jsonArray = toJSON

-- | La duración de carrera de los dos coches en los fixtures que no prueban las
-- diferencias derivadas. Es la de la 11353, y la comparten a propósito: cualquier
-- caso que las use lleva @\/intervals@ con datos, así que 'classificationGaps' no
-- se alcanza.
raceDuration :: ByteString
raceDuration = "7484.859"

-- | Clasificación sin incidencias: los dos coches con las tres banderas en @false@.
resultArray :: ByteString
resultArray =
  "[" <> result 16 "1" "false" "false" "false" raceDuration
    <> "," <> result 1 "2" "false" "false" "false" raceDuration
    <> "]"

-- | El caso medido del coche 23 de la 11353, trasplantado al coche 1: @dnf: true@
-- __con__ @position@. Es el que hace que 'ltStatus' tenga que ser campo propio.
resultWithDnf :: ByteString
resultWithDnf =
  "[" <> result 16 "1" "false" "false" "false" raceDuration
    <> "," <> result 1 "2" "true" "false" "false" raceDuration
    <> "]"

-- | El coche 1 con abandono __y__ descalificación. No se ha observado; fija la
-- prioridad de 'statusOf' para que no la decida el orden de los guardas.
resultDsqAndDnf :: ByteString
resultDsqAndDnf =
  "[" <> result 16 "1" "false" "false" "false" raceDuration
    <> "," <> result 1 "2" "true" "false" "true" raceDuration
    <> "]"

-- | El coche 1 sin tomar la salida. Cero casos en las cuatro sesiones medidas.
resultWithDns :: ByteString
resultWithDns =
  "[" <> result 16 "1" "false" "false" "false" raceDuration
    <> "," <> result 1 "null" "false" "true" "false" "null"
    <> "]"

-- | Clasificación de una sesión de prácticas: @duration@ es la mejor vuelta y llega
-- como número. Los dos tiempos son los del podio de la FP3 de Madrid (11364), y su
-- diferencia real es @+0.166@.
resultPractice :: ByteString
resultPractice =
  "[" <> result 16 "1" "false" "false" "false" "92.797"
    <> "," <> result 1 "2" "false" "false" "false" "92.963"
    <> "]"

-- | Clasificación de una Qualy: @duration@ llega como __arreglo de tres__, con nulos
-- en los segmentos que el piloto no disputó. Los números son los de la Qualy 11357:
-- el 16 corrió las tres Q y vale su Q3 (81.786); el 1 cayó en Q1 y vale su Q1
-- (82.779), o sea @+0.993@ contra la pole y __no__ los @+0.167@ que OpenF1 publica
-- contra el líder de Q1.
resultQualy :: ByteString
resultQualy =
  "[" <> result 16 "1" "false" "false" "false" "[82.612,82.077,81.786]"
    <> "," <> result 1 "2" "false" "false" "false" "[82.779,null,null]"
    <> "]"

-- | El coche 1 con el arreglo de Qualy __entero a nulos__: no marcó tiempo en
-- ninguna Q. No se ha observado; la forma solo se construye a mano.
resultQualyAllNull :: ByteString
resultQualyAllNull =
  "[" <> result 16 "1" "false" "false" "false" "[82.612,82.077,81.786]"
    <> "," <> result 1 "2" "false" "false" "false" "[null,null,null]"
    <> "]"

-- | Clasificación de una carrera: @duration@ es el tiempo __total__, no una vuelta.
-- Los dos son los de la 11361, cuya diferencia publicada es @+3.857@.
resultRace :: ByteString
resultRace =
  "[" <> result 16 "1" "false" "false" "false" "6675.281"
    <> "," <> result 1 "2" "false" "false" "false" "6679.138"
    <> "]"

-- | El coche 1 con @duration@ nulo y __sin ninguna bandera puesta__: el caso medido
-- del coche 23 en la FP3 de hoy (11364), que dio dos vueltas y no cronometró
-- ninguna. Va aparte de 'resultWithDns' para que la ausencia de tiempo no se pruebe
-- a través de una incidencia.
resultNoTime :: ByteString
resultNoTime =
  "[" <> result 16 "1" "false" "false" "false" "92.797"
    <> "," <> result 1 "2" "false" "false" "false" "null"
    <> "]"

-- | Las tres banderas ausentes en los dos objetos. Con @.:@ este fixture no
-- decodifica y se pierde la tabla entera.
resultWithoutFlagKeys :: ByteString
resultWithoutFlagKeys =
  "[" <> resultNoFlags 16 "1"
    <> "," <> resultNoFlags 1 "2"
    <> "]"

-- | Filas ya ensambladas para los casos de procedencia: no prueban el ensamblado,
-- sino lo que 'withProvenance' pone alrededor, así que no pasan por ningún fixture JSON.
liveRowsFixture :: [LiveTimingRow]
liveRowsFixture =
  [ emptyLiveRow
      { ltPosition = 1, ltDriver = "LEC", ltTeam = "Ferrari", ltGap = "LEADER", ltInterval = "-"
      , ltLastLap = "1:21.004", ltBestLap = "-" }
  , emptyLiveRow
      { ltPosition = 2, ltDriver = "NOR", ltTeam = "McLaren", ltGap = "+0.412", ltInterval = "+0.412"
      , ltLastLap = "1:21.390", ltBestLap = "-" }
  ]

-- | La sesión de la carrera 11369 ya mapeada, con los valores que
-- 'feedSessionRace' produce al servirse en 'raceServedAt'.
raceSessionFixture :: SessionInfo
raceSessionFixture =
  SessionInfo
    { siType    = "Race"
    , siName    = "Race"
    , siMeeting = "Spanish Grand Prix"
    , siCircuit = Just "Madring"
    , siGmtOffset = Nothing
    , siState   = Just (StateReading SessionStarted Heard)
    , siLaps    = Just (LapProgress 12 57)
    , siClock   = Just (SessionClock 5400 True)
    , siPart    = Nothing
    , siTrack   = Nothing
    , siCountdown = Nothing
    , siStart   = Nothing
    , siEntries = []
    , siCutOffTime = Nothing
    }

-- | Una sesión con el tipo, el nombre y el gran premio que se le pidan, __sin
-- circuito__, y el resto como en 'raceSessionFixture'.
--
-- __Se construye actualizando y no enumerando los siete campos__: un campo nuevo en
-- 'SessionInfo' dejaría aquí un hueco que el compilador solo avisa, y actualizando
-- lo hereda del fixture.
namedSession :: T.Text -> T.Text -> T.Text -> SessionInfo
namedSession sType sName sMeeting =
  raceSessionFixture
    { siType = sType, siName = sName, siMeeting = sMeeting, siCircuit = Nothing }

-- | Finalizada y dicho por la fuente, que es lo que la otra punta pone en lo guardado.
finalisedHeard' :: StateReading
finalisedHeard' = StateReading SessionFinalised Heard

-- | Un instante del sábado 3 de octubre de 2026 en UTC, el día de la clasificación de
-- Malasia. Las horas pueden pasar de 24, y caen en los días siguientes.
malaysiaAt :: Int -> Int -> Int -> UTCTime
malaysiaAt h m s =
  addUTCTime (fromIntegral (h * 3600 + m * 60 + s)) (UTCTime (fromGregorian 2026 10 3) 0)

-- | La clasificación de Malasia tal como la entrega el microservicio, con el estado
-- del campo que se pida y los avisos de pista que habían llegado hasta un instante.
--
-- Los avisos son los REALES de la grabación, incluida la bandera de la P3 que la foto
-- arrastraba; los de sector se omiten porque la regla no los mira.
malaysiaQuali :: T.Text -> T.Text -> FeedSession
malaysiaQuali upTo field =
  decoded { fsState = field, fsFlags = filter ((<= upTo) . ffUtc) (fsFlags decoded) }
  where
    decoded = either error id (trySession feedSessionMalaysiaQuali)

-- Con «São» en la dirección: el literal va por 'T.Text' y 'TE.encodeUtf8', porque un
-- literal 'ByteString' recorta cada carácter a 8 bits.
feedSessionBrazilQuali :: ByteString
feedSessionBrazilQuali = TE.encodeUtf8
  "{\"siType\":\"Qualifying\",\"siName\":\"Qualifying\",\"siMeeting\":\"São Paulo Grand Prix\",\
  \\"siState\":\"Started\",\"siStartDate\":\"2026-11-07T15:00:00\",\"siGmtOffset\":\"-03:00:00\",\
  \\"siRadio\":[\
  \{\"utc\":\"2026-11-07T14:25:39\",\"car\":\"1\",\
  \\"url\":\"https://livetiming.formula1.com/static/2026/2026-11-08_São_Paulo_Grand_Prix/2026-11-07_Qualifying/TeamRadio/MAXVER01_1_20261107_112539.mp3\"},\
  \{\"utc\":\"2026-11-07T17:55:48\",\"car\":\"23\",\
  \\"url\":\"https://livetiming.formula1.com/static/2026/2026-11-08_São_Paulo_Grand_Prix/2026-11-07_Qualifying/TeamRadio/ALB_23_20261107_145514.mp3\"}]}"

feedSessionQatarP2 :: ByteString
feedSessionQatarP2 =
  "{\"siType\":\"Practice\",\"siName\":\"Practice 2\",\"siMeeting\":\"Qatar Grand Prix\",\
  \\"siState\":\"Finalised\",\"siStartDate\":\"2026-11-27T20:00:00\",\"siGmtOffset\":\"03:00:00\",\
  \\"siRaceControl\":[\
  \{\"utc\":\"2026-11-27T14:38:05\",\"category\":\"Flag\",\"message\":\"DOUBLE YELLOW IN TRACK SECTOR 7\",\
  \\"flag\":\"DOUBLE YELLOW\",\"scope\":\"Sector\",\"sector\":7,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T16:45:00\",\"category\":\"Other\",\"message\":\"RISK OF RAIN FOR F1 FREE PRACTICE 2 IS 0%\",\
  \\"flag\":\"\",\"scope\":\"\",\"sector\":null,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T18:13:00\",\"category\":\"Flag\",\"message\":\"CHEQUERED FLAG\",\
  \\"flag\":\"CHEQUERED\",\"scope\":\"Track\",\"sector\":null,\"car\":\"\",\"lap\":26,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T18:29:00\",\"category\":\"Other\",\"message\":\"RISK OF RAIN FOR F2 QUALIFYING IS 0%\"},\
  \{\"utc\":\"\",\"category\":\"Other\",\"message\":\"SIN HORA\"}],\
  \\"siStatusSeries\":[\
  \{\"utc\":\"2026-11-27T14:36:30.946Z\",\"status\":\"Finalised\"},\
  \{\"utc\":\"2026-11-27T17:00:00.088Z\",\"status\":\"Started\"},\
  \{\"utc\":\"2026-11-27T18:13:00.311Z\",\"status\":\"Finished\"},\
  \{\"utc\":\"2026-11-27T18:21:51.878Z\",\"status\":\"Finalised\"}]}"

fastF1RaceControlJson :: ByteString
fastF1RaceControlJson =
  "{\"start\":\"2026-11-27T17:00:00\",\"statuses\":[\
  \{\"utc\":\"2026-11-27T17:00:00.088Z\",\"status\":\"Started\"},\
  \{\"utc\":\"2026-11-27T17:28:12.561Z\",\"status\":\"Aborted\"},\
  \{\"utc\":\"2026-11-27T18:13:00.086Z\",\"status\":\"Finished\"},\
  \{\"utc\":\"2026-11-27T18:21:51.878Z\",\"status\":\"Finalised\"},\
  \{\"utc\":\"2026-11-27T18:21:53.805Z\",\"status\":\"Ends\"}],\
  \\"messages\":[\
  \{\"utc\":\"2026-11-27T16:25:00\",\"category\":\"Other\",\"message\":\"F2 PIT EXIT OPEN\",\
  \\"flag\":\"\",\"scope\":\"\",\"sector\":null,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T16:45:01\",\"category\":\"Other\",\"message\":\"PINK HEAD PADDING MATERIAL MUST BE USED\",\
  \\"flag\":\"\",\"scope\":\"\",\"sector\":null,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T17:30:44\",\"category\":\"Flag\",\"message\":\"DOUBLE YELLOW IN TRACK SECTOR 10\",\
  \\"flag\":\"DOUBLE YELLOW\",\"scope\":\"Sector\",\"sector\":10,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T18:21:14\",\"category\":\"Flag\",\"message\":\"CLEAR IN TRACK SECTOR 3\",\
  \\"flag\":\"CLEAR\",\"scope\":\"Sector\",\"sector\":3,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"},\
  \{\"utc\":\"2026-11-27T18:29:00\",\"category\":\"Other\",\"message\":\"RISK OF RAIN FOR F2 QUALIFYING IS 0%\",\
  \\"flag\":\"\",\"scope\":\"\",\"sector\":null,\"car\":\"\",\"lap\":null,\"status\":\"\",\"mode\":\"\"}]}"

fastF1WeatherJson :: ByteString
fastF1WeatherJson =
  "{\"samples\":[\
  \{\"utc\":\"2026-11-27T16:45:28\",\"air_temp\":24.8,\"track_temp\":28.2,\"humidity\":69.1,\
  \\"pressure\":1017.7,\"wind_speed\":0.3,\"wind_direction\":274,\"rainfall\":false},\
  \{\"utc\":\"2026-11-27T16:46:28\",\"air_temp\":24.8,\"track_temp\":28.2,\"humidity\":69.3,\
  \\"pressure\":1017.7,\"wind_speed\":0.5,\"wind_direction\":290,\"rainfall\":false},\
  \{\"utc\":\"\",\"air_temp\":24.7}]}"

-- | Las dos primeras lecturas de la P2 de Qatar 2026.
qatarReading1, qatarReading2 :: WeatherReading
qatarReading1 = WeatherReading (Just 24.8) (Just 28.2) (Just 69.1) (Just 1017.7) (Just 0.3) (Just 274) (Just False)
qatarReading2 = qatarReading1 {wrHumidity = Just 69.3, wrWindSpeed = Just 0.5, wrWindDirection = Just 290}

feedSessionMalaysiaQuali :: ByteString
feedSessionMalaysiaQuali =
  "{\"siType\":\"Qualifying\",\"siName\":\"Qualifying\",\
  \\"siMeeting\":\"Bahrain Grand Prix\",\"siState\":\"Started\",\
  \\"siStartDate\":\"2026-10-03T16:00:00\",\"siGmtOffset\":\"08:00:00\",\
  \\"siFlags\":[\
  \{\"utc\":\"2026-10-03T04:59:00\",\"flag\":\"GREEN\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T05:30:00\",\"flag\":\"CHEQUERED\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T08:00:00\",\"flag\":\"GREEN\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T08:18:00\",\"flag\":\"CHEQUERED\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T08:25:00\",\"flag\":\"GREEN\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T08:40:00\",\"flag\":\"CHEQUERED\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T08:47:00\",\"flag\":\"GREEN\",\"scope\":\"Track\"},\
  \{\"utc\":\"2026-10-03T09:00:00\",\"flag\":\"CHEQUERED\",\"scope\":\"Track\"}]}"

-- | La clasificación de Malasia a las 08:30 UTC, en la Q2, como la emite el
-- microservicio: solo lo que no estaba antes, con el último aviso de la foto.
feedSessionMalaysiaQ2 :: ByteString
feedSessionMalaysiaQ2 =
  "{\"siType\":\"Qualifying\",\"siName\":\"Qualifying\",\
  \\"siPart\":2,\"siEntries\":[22,16,10],\"siCutOffTime\":\"1:43.230\",\
  \\"siTrack\":{\"status\":\"1\",\"message\":\"AllClear\"},\
  \\"siNotices\":[{\"utc\":\"2026-10-03T08:22:15\",\"category\":\"Other\",\
  \\"message\":\"FIA STEWARDS: Q1 INCIDENT INVOLVING CAR 18 (STR) NOTED - FAILING TO FOLLOW \
  \RACE DIRECTORS INSTRUCTIONS - MAXIMUM DELTA TIME\"}]}"

-- | Tres filas de la misma foto: el líder de la Q2, un eliminado en la Q1 y uno sin
-- tiempo dentro del 107 % (este último, de las 07:50, cuando nadie lo tenía).
feedRowsMalaysiaQ2 :: ByteString
feedRowsMalaysiaQ2 =
  "[{\"ltPosition\":1,\"ltDriver\":\"VER\",\"ltBestLap\":\"-\",\
  \\"ltPartBests\":[\"1:36.477\",\"-\",\"-\"],\"ltKnockedOut\":false,\"ltCutoff\":false},\
  \{\"ltPosition\":22,\"ltDriver\":\"PER\",\"ltBestLap\":\"1:38.933\",\
  \\"ltPartBests\":[\"1:38.933\",\"-\",\"-\"],\"ltKnockedOut\":true,\"ltCutoff\":false},\
  \{\"ltPosition\":1,\"ltDriver\":\"ANT\",\"ltBestLap\":\"-\",\
  \\"ltPartBests\":[\"-\",\"-\",\"-\"],\"ltKnockedOut\":false,\"ltCutoff\":true}]"

-- | Lo que sirve el peldaño del feed: las filas y la sesión que las nombra.
liveTableFixture :: LiveTable
liveTableFixture = LiveTable (Just raceSessionFixture) liveRowsFixture [] NextUnknown Nothing

-- | 'servedFromBox' sobre 'liveTableFixture', guardada en el instante dado y servida
-- tantos segundos después. Lo que varía entre casos es la edad, y es lo único que
-- queda a la vista.
servedFromBox' :: UTCTime -> NominalDiffTime -> (Origin, LiveTable)
servedFromBox' storedAt age =
  servedFromBox (addUTCTime age storedAt) storedAt liveTableFixture

-- | El sello y el reloj de la sesión de lo servido, que son las dos mitades de la
-- misma decisión.
boxClock :: (Origin, LiveTable) -> (Origin, Maybe SessionClock)
boxClock (origin, table) = (origin, siClock =<< liveSession table)

-- | Lo que sirven los peldaños que no saben de qué sesión hablan — OpenF1 y el
-- dato de ejemplo. __Es «no se sabe» y no una sesión vacía__, que es la distinción
-- que motiva el 'Maybe' de 'Common.Types.liveSession'.
namelessTableFixture :: LiveTable
namelessTableFixture = LiveTable Nothing liveRowsFixture [] NextUnknown Nothing

-- | Las 14:03:22 UTC del 2026-09-11 __con fracción de segundo__, que es lo que da
-- 'getCurrentTime': 'fetchedAtText' tiene que tirarla.
fetchInstant :: UTCTime
fetchInstant = UTCTime (fromGregorian 2026 9 11) 50602.123456

-- | Los parámetros de la sesión en curso, sacados de la opción que se manda de verdad.
latest :: [(T.Text, Maybe T.Text)]
latest = queryParamToList latestSession

-- | Un minuto después de 'fetchInstant': el «ahora» de 'Handler.FastF1.Helper.fastf1Step', distinto
-- de la hora de lo guardado para que no se puedan confundir.
tyreNow :: UTCTime
tyreNow = addUTCTime 60 fetchInstant

-- | Las tres cabeceras de una respuesta con procedencia, buscadas por su nombre
-- __de tipo__, que es el que Servant usa al serializarlas.
headersOf
  :: WithProvenance a
  -> ( ResponseHeader OriginHeaderName T.Text
     , ResponseHeader FetchedAtHeaderName T.Text
     , ResponseHeader SourceHeaderName T.Text
     )
headersOf r = (lookupResponseHeader r, lookupResponseHeader r, lookupResponseHeader r)

-- | La propiedad que 'show' __no__ cumple y que motiva el módulo: una cifra
-- formateada no lleva nunca @e@, porque una celda que dice @1.0e-2@ no comunica una
-- magnitud. El 'Arbitrary' de 'Double' de QuickCheck no genera
-- @NaN@\/@Infinity@ (ver 'roundTripsDouble'), así que todos los casos generados
-- caen en la rama finita, que es justo la que tiene que cumplirla.
neverScientific :: Int -> Double -> Property
neverScientific decimals x =
  T.all (/= 'e') formatted .&&. T.all (/= 'E') formatted
  where
    formatted = formatFixed (decimals `mod` 7) x

-- | El recorte deja una cifra en forma canónica: si queda punto, no puede haber un
-- cero justo antes del final, y el punto no puede ser el último carácter. Cubre de
-- una vez los dos fallos posibles del @dropWhileEnd@ —quedarse corto y pasarse—
-- sobre cualquier magnitud, incluidas las que ningún caso de arriba enumera.
trimLeavesNoTail :: Int -> Double -> Property
trimLeavesNoTail decimals x =
  not (T.isSuffixOf "." trimmed) .&&. not (hasDot && T.isSuffixOf "0" trimmed)
  where
    trimmed = formatTrimmed (decimals `mod` 7) x
    hasDot  = T.any (== '.') trimmed

-- | La forma corta solo se ahorra las horas mientras no las haya, así que a partir
-- de la hora las dos primeras formas son la __misma cadena__. Es lo que hace que
-- elegir entre ellas sea una decisión de ancho por debajo de la hora y nada por
-- encima; los casos de arriba lo fijan en el borde y esto lo extiende al resto.
clockFormsMeet :: Int -> Property
clockFormsMeet n =
  formatClock ClockCompact secs === formatClock ClockHours secs
  where
    -- `mod` con divisor positivo no devuelve negativos ni siquiera con `minBound`,
    -- al contrario que `abs`; es el patrón que ya usan `neverScientific` y
    -- `originRoundTrips`.
    secs = 3600 + (n `mod` 86400)

-- | Lo que hace utilizable la cabecera: lo que el backend escribe es exactamente lo
-- que el widget recupera. Los casos de arriba lo comprueban sobre las etiquetas de
-- hoy; esto lo ata al __tipo__, así que un constructor nuevo cuya etiqueta se olvide
-- en 'originFrom' rompe aquí y no en producción.
--
-- El 'Origin' se genera desde un 'Int' con @mod@ en vez de declarar un 'Arbitrary',
-- que es el patrón que ya usan 'neverScientific' y 'snapIsIdempotent'. __El número
-- de constructores sale del propio tipo__ y no de un literal: hasta el 2026-09-18
-- era un @3@ escrito a mano, con su propio aviso de que se quedaría corto en
-- silencio, y el cuarto constructor lo cumplió.
originRoundTrips :: Int -> Property
originRoundTrips n = originFrom (originLabel origin) === Just origin
  where
    origins = [minBound .. maxBound] :: [Origin]
    origin = origins !! (n `mod` length origins)

-- | El número de fuentes sale del propio tipo y no de un literal, igual que en
-- 'originRoundTrips': si mañana hay una tercera, la propiedad la cubre sin que nadie
-- se acuerde de tocar el módulo.
sourceRoundTrips :: Int -> Property
sourceRoundTrips n = sourceFrom (sourceLabel source) === Just source
  where
    sources = [minBound .. maxBound] :: [Source]
    source = sources !! (n `mod` length sources)

-- | La regla que gobierna el aviso: __callar es privilegio de 'Fresh'__ y de nadie
-- más, con hora o sin ella. Es la propiedad que impide el fallo que motivó el
-- módulo — servir un respaldo sin decirlo—, y la que impide el error simétrico:
-- avisar sobre un dato que sí es bueno.
onlyFreshIsSilent :: Int -> Maybe String -> Property
onlyFreshIsSilent n at = silent === (origin == Fresh)
  where
    origins = [minBound .. maxBound] :: [Origin]
    origin = origins !! (n `mod` length origins)
    silent =
      case originNotice origin (T.pack <$> at) of
        Nothing -> True
        Just _  -> False

-- | Con la referencia primero, la última Δ del otro es su vuelta menos la de la
-- referencia, y la de la referencia es cero: los sectores suman la vuelta.
lastDeltaIsLapDiff
  :: (NonNegative Double, NonNegative Double, NonNegative Double)
  -> (NonNegative Double, NonNegative Double, NonNegative Double)
  -> Property
lastDeltaIsLapDiff (NonNegative r1, NonNegative r2, NonNegative r3) (NonNegative c1, NonNegative c2, NonNegative c3) =
  map last (deltasAgainst AgainstReference [Just (r1, r2, r3), Just (c1, c2, c3)])
    === [0, (c1 + c2 + c3) - (r1 + r2 + r3)]

-- | La base es la vuelta más corta, así que ninguna Δ acaba en negativo.
noneEndsBelowFastest :: [(NonNegative Double, NonNegative Double, NonNegative Double)] -> Bool
noneEndsBelowFastest laps =
  all (>= 0) [last d | d <- deltasAgainst AgainstFastest [Just (a, b, c) | (NonNegative a, NonNegative b, NonNegative c) <- laps]]

-- * El automatismo del GP

-- | El viernes 23 de octubre de 2026, el de la P1 y la P2 de Austin.
austinFriday :: Day
austinFriday = fromGregorian 2026 10 23

-- | Un instante de octubre de 2026 en UTC: día, hora y minuto.
atUtc :: Integer -> Integer -> Integer -> UTCTime
atUtc d h m = UTCTime (fromGregorian 2026 10 (fromInteger d)) (fromInteger (h * 3600 + m * 60))

-- | Las dos sesiones del viernes, a sus horas del calendario (11:30 y 15:00 de México).
austinSlots :: [Auto.Slot]
austinSlots = [practice1Slot, practice2Slot]

-- | Una vez de la grabación, viva o no, con su número, lanzada a las 10:45 de México y
-- con su fichero escrito por última vez en ese instante.
writing :: Bool -> Int -> UTCTime -> Auto.RecordingRun
writing alive runs at =
  Auto.RecordingRun
    { Auto.rrAlive = alive
    , Auto.rrRuns = runs
    , Auto.rrSkipped = 0
    , Auto.rrRetries = 0
    , Auto.rrLaunched = atUtc 23 16 45
    , Auto.rrFile = Just (101025, at)
    }

practice1Slot, practice2Slot :: Auto.Slot
practice1Slot = Auto.Slot "Practice 1" (atUtc 23 17 30)
practice2Slot = Auto.Slot "Practice 2" (atUtc 23 21 0)

-- | Un instante de noviembre de 2026 en UTC: día, hora y minuto.
novUtc :: Integer -> Integer -> Integer -> UTCTime
novUtc d h m = UTCTime (fromGregorian 2026 11 (fromInteger d)) (fromInteger (h * 3600 + m * 60))

-- | Brasil y Las Vegas 2026 con las horas de Jolpica (2026-11-07). Las Vegas cae de
-- viernes a domingo en UTC y de jueves a sábado en México.
brazilSlots, vegasSlots :: [Auto.Slot]
brazilSlots =
  [ Auto.Slot "Practice 1" (novUtc 6 15 30)
  , Auto.Slot "Practice 2" (novUtc 6 19 0)
  , Auto.Slot "Practice 3" (novUtc 7 14 30)
  , Auto.Slot "Qualifying" (novUtc 7 18 0)
  , Auto.Slot "Race"       (novUtc 8 17 0)
  ]
vegasSlots =
  [ Auto.Slot "Practice 1" (novUtc 20 0 30)
  , Auto.Slot "Practice 2" (novUtc 20 4 0)
  , Auto.Slot "Practice 3" (novUtc 21 0 30)
  , Auto.Slot "Qualifying" (novUtc 21 4 0)
  , Auto.Slot "Race"       (novUtc 22 4 0)
  ]

-- | Los dos GP juntos y al revés, como no los da ninguna fuente: el orden no lo pone quien llama.
gpSeason :: [Auto.Slot]
gpSeason = reverse (brazilSlots <> vegasSlots)

-- | Cada día del GP: su nombre, su fecha, cuándo arranca lo primero y sus sesiones.
gpDays :: [Auto.GpDay] -> [(T.Text, Day, Maybe UTCTime, [T.Text])]
gpDays =
  map (\d -> (Auto.gdLabel d, Auto.gdDay d, Auto.plStart <$> listToMaybe (Auto.gdPlan d), map Auto.slotName (Auto.gdSlots d)))

-- | @current\/races.json@ de Jolpica (2026-10-15) con dos carreras tal cual, sin el
-- circuito: EE. UU. (ronda 18, con P2 y P3) y Singapur (ronda 17, con sprint).
jolpicaRaces :: LBS.ByteString
jolpicaRaces =
  "{\"MRData\":{\"xmlns\":\"\",\"series\":\"f1\",\"limit\":\"30\",\"offset\":\"0\",\"total\":\"23\",\"RaceTable\":{\"season\":\"2026\",\"Races\":[\
  \{\"season\":\"2026\",\"round\":\"17\",\"raceName\":\"Singapore Grand Prix\",\"date\":\"2026-10-11\",\"time\":\"12:00:00Z\",\"FirstPractice\":{\"date\":\"2026-10-09\",\"time\":\"08:30:00Z\"},\"Qualifying\":{\"date\":\"2026-10-10\",\"time\":\"13:00:00Z\"},\"Sprint\":{\"date\":\"2026-10-10\",\"time\":\"09:00:00Z\"},\"SprintQualifying\":{\"date\":\"2026-10-09\",\"time\":\"12:30:00Z\"}},\
  \{\"season\":\"2026\",\"round\":\"18\",\"raceName\":\"United States Grand Prix\",\"date\":\"2026-10-25\",\"time\":\"20:00:00Z\",\"FirstPractice\":{\"date\":\"2026-10-23\",\"time\":\"17:30:00Z\"},\"SecondPractice\":{\"date\":\"2026-10-23\",\"time\":\"21:00:00Z\"},\"ThirdPractice\":{\"date\":\"2026-10-24\",\"time\":\"17:30:00Z\"},\"Qualifying\":{\"date\":\"2026-10-24\",\"time\":\"21:00:00Z\"}}]}}}"

-- | Una sesión del calendario que empieza ese día de octubre a las 17:30 UTC.
calendarEntryAt :: Integer -> CalendarEntry
calendarEntryAt d = CalendarEntry "Practice 3" "" (atUtc d 17 30) (atUtc d 18 30)

-- | @systemctl --user list-units 'dashboardF1-auto-*' --all -o json@, con la forma de
-- la salida real: el servicio de un temporizador pendiente sale «dead», y el
-- temporizador de un servicio que corre, «running».
systemdUnits :: T.Text
systemdUnits =
  "[{\"unit\":\"dashboardF1-auto-viernes-2026-10-23-grabacion-p1.service\",\"load\":\"loaded\",\"active\":\"inactive\",\"sub\":\"dead\",\"description\":\"grabación P1, sin cuenta\"},\
  \{\"unit\":\"dashboardF1-auto-viernes-2026-10-23-grabacion-p1.timer\",\"load\":\"loaded\",\"active\":\"active\",\"sub\":\"waiting\",\"description\":\"grabación P1, sin cuenta\"},\
  \{\"unit\":\"dashboardF1-auto-viernes-2026-10-23-vigia.service\",\"load\":\"loaded\",\"active\":\"active\",\"sub\":\"running\",\"description\":\"vigía\"},\
  \{\"unit\":\"dashboardF1-auto-viernes-2026-10-23-vigia.timer\",\"load\":\"loaded\",\"active\":\"active\",\"sub\":\"running\",\"description\":\"vigía\"},\
  \{\"unit\":\"dashboardF1-auto-viernes-2026-10-23-comprobaciones-inicio.service\",\"load\":\"loaded\",\"active\":\"failed\",\"sub\":\"failed\",\"description\":\"comprobaciones de arranque\"}]"

-- | @systemctl --user list-timers 'dashboardF1-auto-*' --all -o json@ del mismo día: el
-- de la grabación, pendiente; el del vigía, ya disparado y con su pieza corriendo, con
-- @next@ y @left@ a @null@ (la forma de la salida real).
systemdTimers :: T.Text
systemdTimers =
  "[{\"next\":1792773900000000,\"left\":1792773900000000,\"last\":null,\"passed\":null,\"unit\":\"dashboardF1-auto-viernes-2026-10-23-grabacion-p1.timer\",\"activates\":\"dashboardF1-auto-viernes-2026-10-23-grabacion-p1.service\"},\
  \{\"next\":null,\"left\":null,\"last\":1792107727106094,\"passed\":24320014707,\"unit\":\"dashboardF1-auto-viernes-2026-10-23-vigia.timer\",\"activates\":\"dashboardF1-auto-viernes-2026-10-23-vigia.service\"}]"

-- | @\/api\/live@ con esa sesión en ese estado, y sin filas.
liveOf :: T.Text -> SessionState -> StateBasis -> LiveTable
liveOf name st basis =
  LiveTable
    (Just ((stateless "United States Grand Prix") {siName = name, siState = Just (StateReading st basis)}))
    []
    []
    NextUnknown Nothing

-- | Un token inventado con la forma del de F1TV (un JWT): caduca el domingo 25 a las
-- 18:40 UTC y lleva un nombre que no puede salir en ninguna línea.
fakeTokenParts :: [T.Text]
fakeTokenParts =
  [ "eyJhbGciOiJub25lIn0"
  , "eyJleHAiOjE3OTI5NTM2MDAsIkZpcnN0TmFtZSI6Ik5hZGllIiwiU3Vic2NyaWJlcklkIjoiMCJ9"
  , "firma"
  ]

-- | El JWT crudo, como lo guardaba el @f1auth.json@ de FastF1 3.8.
fakeJwt :: ByteString
fakeJwt = BC.pack (T.unpack (T.intercalate "." fakeTokenParts))

-- | Un @f1auth_token.json@ con esa versión y ese @expires_at@, escrito tal cual.
tokenJson :: Int -> String -> ByteString
tokenJson version expires =
  BC.pack ("{\"version\": " <> show version <> ", \"value\": \"" <> BC.unpack fakeJwt <> "\", \"expires_at\": " <> expires <> "}")

-- | El fichero del token como lo escribe FastF1 3.9, con el JWT inventado en @value@ y
-- @expires_at@ a las 18:45 UTC: con el margen de FastF1 deja de servir a las 18:40.
fakeToken :: ByteString
fakeToken = tokenJson 1 "1792953900.0"

-- | Una ruta de @dashboardF1-record@ del store, como la que pone @nix run .#auto@.
storeRecorder :: FilePath
storeRecorder = "/nix/store/l1n2f98y39fnd80fy8ig28x4hskbliql-dashboardF1-record/bin/dashboardF1-record"

storeReader :: FilePath
storeReader = "/nix/store/8pzdra310y8yw52xlwa5lnr3z1njd2r3-dashboardF1-observa/bin/dashboardF1-observa"

storeMemory :: FilePath
storeMemory = "/nix/store/0aaa000000000000000000000000000a-dashboardF1-memoria/bin/dashboardF1-memoria"

storeManualVigia :: FilePath
storeManualVigia = "/nix/store/0bbb000000000000000000000000000b-dashboardF1-vigia-manual/bin/dashboardF1-vigia-manual"

storeTools :: Auto.Tools
storeTools = Auto.Tools storeRecorder storeReader storeMemory storeManualVigia

-- | Una línea del vigía manual, como la escribe su guion.
manualLine :: T.Text
manualLine = "20:16:06 live=fresh/feed fetched=- sesion=Qualifying estado=Started vuelta=- filas=22 t=1.774999s openf1=401"

-- | Lo que leyó el lector con `live-99.js` en «vivo» (prueba de la 99).
vivoReading :: Auto.PageReading
vivoReading =
  Auto.PageReading
    { Auto.prBand = "Singapore Grand Prix · Singapore · Race En marcha United States Grand Prix · en 9 d 23 h 33 min"
    , Auto.prState = "En marcha"
    , Auto.prNext = "United States Grand Prix · en 9 d 23 h 33 min"
    , Auto.prRows = 22
    , Auto.prTimingNotes = []
    , Auto.prLive = True
    , Auto.prLap = "más rápida"
    , Auto.prLapNotes = []
    , Auto.prFrontiers = ["Inicio 0.000 s", "S1 0.000 s", "S2 0.000 s", "S3 −0.999 s"]
    , Auto.prProblems = []
    }

-- | Lo mismo en «acabada»: sin Live y con el aviso de la sesión acabada.
acabadaReading :: Auto.PageReading
acabadaReading =
  vivoReading
    { Auto.prBand = "Singapore Grand Prix · Singapore · Race Finalizada United States Grand Prix · en 9 d 23 h 32 min"
    , Auto.prState = "Finalizada"
    , Auto.prNext = "United States Grand Prix · en 9 d 23 h 32 min"
    , Auto.prLive = False
    , Auto.prLapNotes = ["Sesión acabada: lo último del directo"]
    }

-- | Una respuesta real del lector a «lee» (prueba de la 99, `live-99.js` con «caida»):
-- `/api/live` cortado, la banda conserva «En marcha» y salen cuatro problemas.
readerCaida :: T.Text
readerCaida =
  "{\"orden\":\"lee\",\"ok\":true,\"ms\":9,\"lectura\":{\"url\":\"http://127.0.0.1:3001/?retraso=0\",\"banda\":{\"te\
  \xto\":\"Singapore Grand Prix · Singapore · Race En marcha United States Grand Prix · en 9 d 23 h 3\
  \3 min\",\"estado\":\"En marcha\",\"siguiente\":\"United States Grand Prix · en 9 d 23 h 33 min\",\"aviso\":\
  \\"\",\"banderas\":[]},\"liveTiming\":{\"texto\":\"Live Timing Columnas ▾ Live Pos Driver Team Gap Interva\
  \l Last Lap Best Lap Estado 1 VER Red Bull Racing LEADER - 1:37.840 1:36.201 2 LEC Ferrari +7.335\
  \ +7.335 1:37.660 1:35.202 3 ANT Mercedes +24.573 +17.238 1:37.846 1:35.589 4 NOR McLaren +40.506\
  \ +15.933 1:42.030 1:36.282 5 PIA McLaren +49.644 +9.138 1:37.799 1:35.665 6 HAM Ferrari +53.188 \
  \+3.544 1:40.601 1:36.922 7 LAW Racing Bulls +81.666 +28.478 1:37.853 1:37.193 8 HUL Audi +83.386\
  \ +1.720 1:37.671 1:37.055 9 RUS Mercedes +84.677 +1.291 1:37.934 1:36.722 10 HAD Red Bull Racing\
  \ +90.862 +6.185 1:40.757 1:35.917 11 GAS Alpine +1 LAP +12.066 1:38.967 1:37.390 12 BEA Haas F1 \
  \Team +1 LAP +2.835 1:38.494 1:37.556 13 OCO Haas F1 Team +1 LAP +20.641 1:40.836 1:38.129 14 SAI\
  \ Williams +1 LAP +32.492 1:39.526 1:38.326 15 LIN Racing Bulls +1 LAP +2.811 1:39.814 1:38.154 1\
  \6 ALO Aston Martin +1 LAP +13.504 1:41.614 1:38.032 17 PER Cadillac +2 LAPS +47.680 1:39.135 1:3\
  \8.574 18 ALB Williams +1 LAP +10.442 1:37.985 1:37.436 DNF 19 BOT Cadillac +3 LAPS +95.962 1:41.\
  \596 1:40.171 20 STR Aston Martin +1 LAP +15.240 1:42.216 1:39.137 DNF 21 COL Alpine +78.203 +2.2\
  \55 1:40.312 1:39.265 DNF 22 BOR Audi +40.541 +0.802 1:45.080 1:40.486 DNF\",\"cabecera\":\"Live Timi\
  \ng Columnas ▾ Live\",\"columnas\":[\"Pos\",\"Driver\",\"Team\",\"Gap\",\"Interval\",\"Last Lap\",\"Best Lap\",\"Es\
  \tado\"],\"filas\":[[\"1\",\"VER\",\"Red Bull Racing\",\"LEADER\",\"-\",\"1:37.840\",\"1:36.201\",\"\"],[\"2\",\"LEC\",\"\
  \Ferrari\",\"+7.335\",\"+7.335\",\"1:37.660\",\"1:35.202\",\"\"],[\"3\",\"ANT\",\"Mercedes\",\"+24.573\",\"+17.238\",\"\
  \1:37.846\",\"1:35.589\",\"\"],[\"4\",\"NOR\",\"McLaren\",\"+40.506\",\"+15.933\",\"1:42.030\",\"1:36.282\",\"\"],[\"5\"\
  \,\"PIA\",\"McLaren\",\"+49.644\",\"+9.138\",\"1:37.799\",\"1:35.665\",\"\"],[\"6\",\"HAM\",\"Ferrari\",\"+53.188\",\"+3\
  \.544\",\"1:40.601\",\"1:36.922\",\"\"],[\"7\",\"LAW\",\"Racing Bulls\",\"+81.666\",\"+28.478\",\"1:37.853\",\"1:37.1\
  \93\",\"\"],[\"8\",\"HUL\",\"Audi\",\"+83.386\",\"+1.720\",\"1:37.671\",\"1:37.055\",\"\"],[\"9\",\"RUS\",\"Mercedes\",\"+8\
  \4.677\",\"+1.291\",\"1:37.934\",\"1:36.722\",\"\"],[\"10\",\"HAD\",\"Red Bull Racing\",\"+90.862\",\"+6.185\",\"1:40\
  \.757\",\"1:35.917\",\"\"],[\"11\",\"GAS\",\"Alpine\",\"+1 LAP\",\"+12.066\",\"1:38.967\",\"1:37.390\",\"\"],[\"12\",\"BE\
  \A\",\"Haas F1 Team\",\"+1 LAP\",\"+2.835\",\"1:38.494\",\"1:37.556\",\"\"],[\"13\",\"OCO\",\"Haas F1 Team\",\"+1 LAP\
  \\",\"+20.641\",\"1:40.836\",\"1:38.129\",\"\"],[\"14\",\"SAI\",\"Williams\",\"+1 LAP\",\"+32.492\",\"1:39.526\",\"1:38\
  \.326\",\"\"],[\"15\",\"LIN\",\"Racing Bulls\",\"+1 LAP\",\"+2.811\",\"1:39.814\",\"1:38.154\",\"\"],[\"16\",\"ALO\",\"As\
  \ton Martin\",\"+1 LAP\",\"+13.504\",\"1:41.614\",\"1:38.032\",\"\"],[\"17\",\"PER\",\"Cadillac\",\"+2 LAPS\",\"+47.6\
  \80\",\"1:39.135\",\"1:38.574\",\"\"],[\"18\",\"ALB\",\"Williams\",\"+1 LAP\",\"+10.442\",\"1:37.985\",\"1:37.436\",\"D\
  \NF\"],[\"19\",\"BOT\",\"Cadillac\",\"+3 LAPS\",\"+95.962\",\"1:41.596\",\"1:40.171\",\"\"],[\"20\",\"STR\",\"Aston Mar\
  \tin\",\"+1 LAP\",\"+15.240\",\"1:42.216\",\"1:39.137\",\"DNF\"],[\"21\",\"COL\",\"Alpine\",\"+78.203\",\"+2.255\",\"1:\
  \40.312\",\"1:39.265\",\"DNF\"],[\"22\",\"BOR\",\"Audi\",\"+40.541\",\"+0.802\",\"1:45.080\",\"1:40.486\",\"DNF\"]],\"a\
  \visos\":[]},\"lapComparison\":{\"texto\":\"Lap Comparison Delta por sectores Vuelta más rápida última \
  \Live Inicio 0.000 s S1 0.000 s S2 0.000 s S3 −0.999 s 0.000 s −0.200 s −0.400 s −0.600 s −0.800 \
  \s −1.000 s Δ contra Referencia - - - VER (referencia) —— LEC: por encima, va por detrás\",\"cabece\
  \ra\":\"Lap Comparison Delta por sectores Vuelta más rápida última Live\",\"live\":true,\"vuelta\":\"más \
  \rápida\",\"avisos\":[],\"fronteras\":[\"Inicio 0.000 s\",\"S1 0.000 s\",\"S2 0.000 s\",\"S3 −0.999 s\"],\"punt\
  \osCurva\":4},\"problemas\":[\"falló GET http://127.0.0.1:3001/api/live: net::ERR_EMPTY_RESPONSE\",\"co\
  \nsola: Failed to load resource: net::ERR_EMPTY_RESPONSE\",\"falló GET http://127.0.0.1:3001/api/li\
  \ve: net::ERR_EMPTY_RESPONSE\",\"consola: Failed to load resource: net::ERR_EMPTY_RESPONSE\"]}}"

-- | Lo que contesta la instancia con la P1 empezada, oída en el feed.
practice1Reply :: Auto.LiveReply
practice1Reply =
  Auto.LiveReply (Just "fresh") (Just "feed") Nothing (encode (liveOf "Practice 1" SessionStarted Heard))

-- | El vigía de un viernes cuya última sesión es la P2, minuto a minuto, ya pasada su hora.
runVigia :: [(Maybe LiveTable, Maybe Int)] -> Auto.VigiaWatch
runVigia = foldl (\w (t, c) -> Auto.vigiaStep (atUtc 23 22 0) practice2Slot t c w) Auto.Watching

runningP2, finalP2, quiet200 :: (Maybe LiveTable, Maybe Int)
runningP2 = (Just (liveOf "Practice 2" SessionStarted Heard), Just 200)
finalP2 = (Just (liveOf "Practice 2" SessionFinalised Heard), Just 401)
quiet200 = (Just (liveOf "Practice 2" SessionFinalised Heard), Just 200)

-- | Líneas tal cual de los logs de días de GP: un 429 de OpenF1 y dos cortes del feed
-- (un `Broken pipe` y un `SSLError`, con las tres líneas de cada uno que dicen «error»),
-- y otras del mismo log que no lo dicen aunque nombren `ssl` o el corte.
gpLogLines :: [T.Text]
gpLogLines =
  [ "backend | 2026-10-10T08:10:13.721Z [openf1] laps?session_key=latest 429 0.153 s: {\"detail\":\"Rate limit exceeded. Max 3 requests/second.\",\"error\":\"Too Many Requests\"}"
  , "fastf1  | 2026-10-10T14:45:40Z Receive error: [Errno 32] Broken pipe"
  , "fastf1  | 2026-10-10T14:45:40Z   File \"/nix/store/h097imm3w6dpx10qynrd2sz9fks2wbq8-python3-3.12.11/lib/python3.12/ssl.py\", line 1232, in recv"
  , "fastf1  | 2026-10-10T14:45:40Z BrokenPipeError: [Errno 32] Broken pipe"
  , "fastf1  | 2026-10-10T14:45:40Z <signalrcore.transport.websockets.websocket_transport.WebsocketTransport object at 0x7425096da4e0> [Errno 32] Broken pipe"
  , "fastf1  | 2026-10-10T14:45:40Z [Errno 32] Broken pipe <class 'BrokenPipeError'>"
  , "fastf1  | 2026-10-02T05:50:26Z Receive error: [SSL] record layer failure (_ssl.c:2580)"
  , "fastf1  | 2026-10-02T05:50:26Z ssl.SSLError: [SSL] record layer failure (_ssl.c:2580)"
  , "fastf1  | 2026-10-02T05:50:26Z [SSL] record layer failure (_ssl.c:2580) <class 'ssl.SSLError'>"
  , "backend | 2026-10-10T08:08:47.986Z [openf1] sessions?date_end>=2026-10-10T08:08:47Z 200 0.757 s"
  ]

-- | Un corte «Socket closed» tal cual, del log del viernes de EE. UU.: cuatro líneas dicen
-- «error» (también @raise SocketClosedError()@, que no dice «socket closed»).
socketClosedLines :: [T.Text]
socketClosedLines =
  [ "fastf1  | 2026-10-23T17:31:48Z Receive error: Socket closed by the the server"
  , "fastf1  | 2026-10-23T17:31:48Z Traceback (most recent call last):"
  , "fastf1  | 2026-10-23T17:31:48Z   File \"/nix/store/ns6z1d4j0i5ilyfk8cy8kl2w583qwhk2-python3-3.12.11-env/lib/python3.12/site-packages/signalrcore/transport/sockets/base_socket_client.py\", line 165, in run"
  , "fastf1  | 2026-10-23T17:31:48Z     message = self._recv_frame()"
  , "fastf1  | 2026-10-23T17:31:48Z               ^^^^^^^^^^^^^^^^^^"
  , "fastf1  | 2026-10-23T17:31:48Z   File \"/nix/store/ns6z1d4j0i5ilyfk8cy8kl2w583qwhk2-python3-3.12.11-env/lib/python3.12/site-packages/signalrcore/transport/websockets/websocket_client.py\", line 147, in _recv_frame"
  , "fastf1  | 2026-10-23T17:31:48Z     fin, opcode, data = self._read_one_frame()"
  , "fastf1  | 2026-10-23T17:31:48Z                         ^^^^^^^^^^^^^^^^^^^^^^"
  , "fastf1  | 2026-10-23T17:31:48Z   File \"/nix/store/ns6z1d4j0i5ilyfk8cy8kl2w583qwhk2-python3-3.12.11-env/lib/python3.12/site-packages/signalrcore/transport/websockets/websocket_client.py\", line 142, in _read_one_frame"
  , "fastf1  | 2026-10-23T17:31:48Z     data = self._recv_exactly(payload_len)"
  , "fastf1  | 2026-10-23T17:31:48Z            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^"
  , "fastf1  | 2026-10-23T17:31:48Z   File \"/nix/store/ns6z1d4j0i5ilyfk8cy8kl2w583qwhk2-python3-3.12.11-env/lib/python3.12/site-packages/signalrcore/transport/websockets/websocket_client.py\", line 106, in _recv_exactly"
  , "fastf1  | 2026-10-23T17:31:48Z     raise SocketClosedError()"
  , "fastf1  | 2026-10-23T17:31:48Z signalrcore.transport.sockets.errors.SocketClosedError: Socket closed by the the server"
  , "fastf1  | 2026-10-23T17:31:48Z "
  , "fastf1  | 2026-10-23T17:31:48Z <signalrcore.transport.websockets.websocket_transport.WebsocketTransport object at 0x7c5ad447d7f0> Socket closed by the the server"
  , "fastf1  | 2026-10-23T17:31:48Z Socket closed by the the server <class 'signalrcore.transport.sockets.errors.SocketClosedError'>"
  ]

-- | Tres conexiones al feed que no abren, tal cual, de los logs de EE. UU.: dos dicen
-- «error» (las de @urlopen@) y la tercera no.
feedRefusedLines :: [T.Text]
feedRefusedLines =
  [ "fastf1  | 2026-10-25T20:19:42Z AuthHubConnection"
  , "fastf1  | 2026-10-25T20:19:42Z [Errno 104] Connection reset by peer"
  , "fastf1  | 2026-10-25T21:33:56Z AuthHubConnection"
  , "fastf1  | 2026-10-25T21:33:56Z <urlopen error [Errno 104] Connection reset by peer>"
  , "fastf1  | 2026-10-23T17:33:25Z AuthHubConnection"
  , "fastf1  | 2026-10-23T17:33:25Z <urlopen error [SSL: UNEXPECTED_MESSAGE] unexpected message (_ssl.c:1010)>"
  ]

-- | Una hora UTC: año, mes, día, hora y minuto.
utcAt :: Integer -> Int -> Int -> Int -> Int -> UTCTime
utcAt y m d h mi = UTCTime (fromGregorian y m d) (fromIntegral (h * 3600 + mi * 60))

-- | São Paulo 2026 (ronda 20) en Jolpica, sin la FP2 ni la FP3.
saoPaulo :: JolpicaRace
saoPaulo =
  JolpicaRace 2026 20 "Brazilian Grand Prix"
    [(Race, utcAt 2026 11 8 17 0), (Practice1, utcAt 2026 11 6 14 30), (Qualifying, utcAt 2026 11 7 18 0)]

-- | Una sesión de la lista de un año de OpenF1, de una hora.
listed :: Int -> Bool -> T.Text -> UTCTime -> Of1Listed
listed key cancelled name start =
  Of1Listed key cancelled (Of1Session name name 1300 start (addUTCTime 3600 start) Nothing Nothing)

-- | São Paulo 2026 en OpenF1, con sus claves medidas en la 149.
listedSaoPaulo :: [Of1Listed]
listedSaoPaulo =
  [ listed 11405 False "Practice 1" (utcAt 2026 11 6 14 30)
  , listed 11408 False "Qualifying" (utcAt 2026 11 7 18 0)
  , listed 11412 False "Race" (utcAt 2026 11 8 17 0)
  ]

-- | Un fin de semana con sprint (Miami, ronda 4), con claves inventadas: la FP1 y la
-- clasificación del sprint el mismo viernes.
miami :: JolpicaRace
miami =
  JolpicaRace 2026 4 "Miami Grand Prix"
    [ (Race, utcAt 2026 5 3 20 0), (Practice1, utcAt 2026 5 1 16 30), (SprintQualifying, utcAt 2026 5 1 20 30)
    , (Sprint, utcAt 2026 5 2 16 0), (Qualifying, utcAt 2026 5 2 20 0) ]

listedMiami :: [Of1Listed]
listedMiami =
  [ listed 401 False "Practice 1" (utcAt 2026 5 1 16 30)
  , listed 402 False "Sprint Qualifying" (utcAt 2026 5 1 20 30)
  , listed 403 False "Sprint" (utcAt 2026 5 2 16 0)
  , listed 404 False "Qualifying" (utcAt 2026 5 2 20 0)
  , listed 405 False "Race" (utcAt 2026 5 3 17 0)
  ]

-- | Dos sesiones de @/sessions?year=@: una entera y otra cancelada sin más campos que
-- los obligatorios; la primera sin @is_cancelled@.
openF1YearSessions :: ByteString
openF1YearSessions =
  "[{\"session_key\":11412,\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"date_start\":\"2026-11-08T17:00:00+00:00\",\
  \\"date_end\":\"2026-11-08T19:00:00+00:00\",\"meeting_key\":1300},\
  \{\"session_key\":9999,\"session_type\":\"Race\",\"session_name\":\"Race\",\
  \\"date_start\":\"2026-04-12T15:00:00+00:00\",\
  \\"date_end\":\"2026-04-12T17:00:00+00:00\",\"meeting_key\":1280,\
  \\"is_cancelled\":true}]"

-- | Lo que da @/fastf1/stints@ de una sesión cortada, con un compuesto y una vida nulos.
fastF1StintsJson :: ByteString
fastF1StintsJson =
  "{\"complete\":false,\"stints\":[\
  \{\"driver_number\":18,\"compound\":\"SOFT\",\"lap_start\":1,\"lap_end\":3,\"tyre_age_at_start\":0},\
  \{\"driver_number\":11,\"compound\":null,\"lap_start\":22,\"lap_end\":46,\"tyre_age_at_start\":null}]}"

-- | Australia 2026, el 1: entra en la 11 y sale en la 12 (OpenF1 pone el cambio una antes).
australiaWhole :: FastF1Stints
australiaWhole =
  FastF1Stints True [Of1Stint 1 (Just "MEDIUM") 1 (Just 11) 0, Of1Stint 1 (Just "HARD") 12 (Just 58) 0]

-- | México 2026 cortada en la 56 de 71; los stints, ilustrativos.
mexicoCut :: FastF1Stints
mexicoCut =
  FastF1Stints False [Of1Stint 4 (Just "MEDIUM") 1 (Just 30) 0, Of1Stint 4 (Just "HARD") 31 (Just 56) 0]

openMexico :: [Of1Stint]
openMexico = [Of1Stint 4 (Just "MEDIUM") 1 (Just 30) 0, Of1Stint 4 (Just "HARD") 31 (Just 71) 0]

-- | La acción en un hilo aparte: su hilo y dónde deja el resultado, también la excepción.
forkResult :: IO a -> IO (ThreadId, MVar (Either SomeException a))
forkResult io = do
  box <- newEmptyMVar
  tid <- forkIO (try io >>= putMVar box)
  pure (tid, box)

-- | Espera a que se cumpla, como mucho 2 s; si no, la prueba falla.
waitFor :: IO Bool -> IO ()
waitFor cond = timeout 2000000 loop `shouldReturn` Just ()
  where
    loop = cond >>= \ok -> if ok then pure () else threadDelay 1000 >> loop

-- | El hilo está bloqueado, en lo que sea (una MVar o una transacción).
isBlocked :: ThreadId -> IO Bool
isBlocked tid = (\s -> case s of ThreadBlocked _ -> True; _ -> False) <$> threadStatus tid

-- | El 'ErrorCall' con que acabó, o 'Nothing' si acabó bien o con otra excepción.
errorCallOf :: Either SomeException a -> Maybe ErrorCall
errorCallOf = either fromException (const Nothing)
