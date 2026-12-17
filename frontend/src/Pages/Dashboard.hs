{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo       #-}

-- | Página Dashboard (un módulo por flujo, convención @Pages.\<Flujo\>@).
--
-- La pantalla no monta widgets hardcodeados: se **deriva de un 'Layout'**
-- ('Common.Types'). 'renderWidget' despacha por
-- 'widgetType' a los widgets existentes ('liveTimingWidget' \/ 'comparisonWidget' \/ …) y
-- da un placeholder para los tipos aún no implementados. Una pestaña por layout de la lista
-- guardada ('Common.OwnLayouts.readOwnLayouts') conmuta entre ellos sosteniendo el id del
-- activo; todos se montan una vez, cada uno en su capa y en el orden de las pestañas, y los
-- inactivos se ocultan ('layer'). Único consumidor de
-- 'Layout'\/'WidgetConfig'\/'WidgetType'\/'WidgetParams'\/'WidgetId'.
--
-- __Desde el 2026-09-07 el layout coloca de verdad.__ Hasta entonces los widgets
-- se montaban como hermanos sobre una rejilla @auto-fit@ y el rectángulo de cada
-- 'WidgetConfig' —que existe desde el 2026-09-03 y está probado en
-- "Common.Layout"— no lo miraba nadie. Ahora 'slot' envuelve cada widget en su
-- rectángulo y la rejilla desaparece. Lo que el @.css@ ya no puede saber lo emite
-- 'Common.Layout.slotStyle', porque depende del dato y no de la clase.
--
-- __Los 'WidgetId' se escriben aquí__, uno por widget y a mano: desde el
-- 2026-09-01 la identidad no se deriva del tipo, así que los layouts de este
-- módulo son quienes la ponen. Un typo no lo caza el compilador; se nota al usar
-- lo que referencia por id, no al compilar.
--
module Pages.Dashboard where

import           Client                        (fetchJson)
import           Common.Blend                  (Blend, blendFromKey, blendKey,
                                                blendLabel, blendOnOpen,
                                                blendStoreKey, blendsInOrder)
import           Common.Carry                 (Board (..), Carry (..),
                                                Grip (..), Hand (..),
                                                Scene (..), boardOf, scene,
                                                stepBoard)
import           Common.ComparisonCard         (CardControl, defaultControl)
import           Common.Format                 (ClockForm (..), formatClock)
import           Common.Group                  (GroupEdit, applyGroupEdit)
import           Common.Highlight              (shortcutFromStored, shortcutKey,
                                                storedShortcut, toggleShortcut)
import           Common.Layout                 (catalog, firstHole, slotStyle,
                                                widgetTypeLabel)
import           Common.Origin                 (Sourced (..))
import           Common.OwnLayouts             (OwnLayout (..), Template (..),
                                                addCopy, addFromTemplate,
                                                copyName, deleteOwn, layoutsKey,
                                                ownLayout, readOwnLayouts, renameOwn,
                                                saveOwnLayouts, templateCards, templates)
import           Common.Pair                   (CardPair (..), Junction (..),
                                                alignColumns,
                                                keepPaired)
import           Common.Route                  (circuitSeasonsPathFor, seasonPath)
import           Common.Saved                  (Restored (..), Shown (..),
                                                atFactory, factoryShown,
                                                resetQuestion, restoreLayout,
                                                sameShown, saveLayout, savedKey,
                                                unfitNote)
import           Common.Session                (SeasonRace (..),
                                                SeasonSession (..),
                                                SessionKey (..),
                                                SessionPick (..),
                                                chosenDelay, deferrable,
                                                fetchedSession,
                                                latestStartedKey, queryWith,
                                                renderSessionKey, rollingKey,
                                                selectorLabel,
                                                selectorRaces, sessionCodeText,
                                                sessionFromUrl)
import           Common.Shown                  (DelayChoice (..),
                                                DelayMode (..), Kept (..),
                                                Poll (..), choiceDelay,
                                                choiceOnOpen, delayFromUrl,
                                                delayKey, delayModeKey,
                                                delayQuery, keepLast,
                                                keptNothing, landed, readDelay,
                                                storedMode)
import           Common.Types                  (BandFlag (..), BandPiece,
                                                Countdown, Layout (..),
                                                LayoutId, LiveTable (..),
                                                SessionClock,
                                                SessionInfo (..),
                                                StateReading (..),
                                                TrackCondition, UpNext (..),
                                                WidgetConfig (..),
                                                WidgetId (..), WidgetType (..),
                                                bandMark, bandNote, bandPieces,
                                                bandRight, catchUp,
                                                countdownAfter, countdownText,
                                                flagName, isDerived, pieceFlag,
                                                pieceSeparator, pieceWord,
                                                sessionTitle, shownClock,
                                                shownNext, tickClock)
import           Control.Applicative           ((<|>))
import           Control.Concurrent            (threadDelay)
import           Control.Monad                 (forM_, join, mfilter, when)
import           Control.Monad.IO.Class        (liftIO)
import           Data.List                     (find)
import           Data.IORef                    (IORef, newIORef, readIORef,
                                                writeIORef)
import           Data.Map                      (Map)
import qualified Data.Map                      as Map
import           Data.Maybe                    (fromMaybe, isJust, isNothing,
                                                listToMaybe)
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import           Data.Time.Clock               (UTCTime (..), getCurrentTime)
import           Data.Time.Clock.POSIX         (utcTimeToPOSIXSeconds)
import qualified GHCJS.DOM                     as DOM (currentWindowUnchecked)
import qualified GHCJS.DOM.DOMRectReadOnly     as DOM (getHeight, getWidth)
import qualified GHCJS.DOM.Element             as DOM (closest,
                                                       getBoundingClientRect,
                                                       removeAttribute,
                                                       setAttribute)
import qualified GHCJS.DOM.EventM              as DOM (event, mouseClientXY, on,
                                                       preventDefault, stopPropagation,
                                                       target)
import qualified GHCJS.DOM.GlobalEventHandlers as DOM (blur, click, keyDown, keyUp,
                                                       mouseDown, mouseMove,
                                                       mouseUp)
import qualified GHCJS.DOM.History             as History (pushState,
                                                           replaceState)
import qualified GHCJS.DOM.HTMLElement         as DOM (focus)
import qualified GHCJS.DOM.HTMLInputElement    as Input (getValue, select)
import qualified GHCJS.DOM.KeyboardEvent       as Key (getKey)
import qualified GHCJS.DOM.Location            as Location (getHref,
                                                            getPathname,
                                                            getSearch)
import qualified GHCJS.DOM.MouseEvent          as Mouse (getAltKey, getButton)
import qualified GHCJS.DOM.Node                as Node (getIsConnected)
import qualified GHCJS.DOM.ParentNode          as DOM (querySelector)
import qualified GHCJS.DOM.Types               as DOM (Element (..),
                                                       HTMLElement (..), HTMLInputElement,
                                                       History, JSVal,
                                                       MouseEvent (..),
                                                       uncheckedCastTo)
import qualified GHCJS.DOM.Window              as Window (getHistory,
                                                          getLocation)
import qualified GHCJS.DOM.WindowEventHandlers as DOM (popState)
import           Language.Javascript.JSaddle   (JSM, eval, jsNull, liftJSM,
                                                valToNumber)
import           Pages.Dashboard.Helper        (JunctionHold (..), addCard,
                                                blockStyle, cardChanges,
                                                cardKeys, cardStart, dropCard,
                                                droppable, forgetCard,
                                                grabJunction, junctionSpots,
                                                junctionStrips, pairBlocks,
                                                pairHandles,
                                                slotAttrs, spotStyle,
                                                stepJunction, stripStyle,
                                                unpairCard)
import           Reflex.Dom
import           Stored                        (readStored, removeStored,
                                                writeStored)
import           Widgets.Card                  (CardExtras (..), closeButton)
import           Widgets.Comparison            (comparisonWidget, svgEl)
import           Widgets.Groups                (GroupContext (..), cardExtras,
                                                rowTitle)
import           Widgets.Historical            (constructorStatsWidget,
                                                driverStatsWidget)
import           Widgets.Live                  (LiveView (..), chosenPoll,
                                                delayedLive, livePoll,
                                                shownView)
import           Widgets.Live.Helper           (liveAside, missingTitle,
                                                sessionOf)
import           Widgets.LiveTiming            (liveTimingWidget)
import           Widgets.RaceControl           (raceControlWidget)
import           Widgets.Radio                 (radioWidget)
import           Widgets.TyreStrategy          (tyreStrategyWidget)
import           Widgets.Weather               (weatherBand, weatherWidget)

-- | Pantalla del dashboard: la cabecera —título y conmutación de layouts—, la
-- __banda de sesión__ y el __lienzo__ con los layouts de la lista, cada widget en su
-- rectángulo; solo se ve el activo.
--
-- __La lista sale de lo guardado__ ('Common.OwnLayouts.layoutsKey', sin ella las cuatro de
-- fábrica) y aquí no se escribe. Cada layout es una capa con la clave @(orden, id)@, así que
-- las capas van en el orden de las pestañas; cada una lee lo suyo al montarse. Que lo
-- guardado de un layout no encajara se mira una vez al abrir, para los asteriscos.
--
-- __Los tres son hermanos, y el lienzo no lleva encabezado dentro__: los widgets se
-- colocan desde la esquina de arriba de su contenedor, así que cualquier cosa en
-- flujo dentro de él la taparía el widget de @y = 0@. Cabecera y banda van delante
-- en el flujo, y el lienzo se lleva el resto de la ventana.
--
-- __Cabecera y banda van dentro de una misma barra pegajosa__ (@.top-bar@), y ése
-- es el único sitio del que no se escapan al deslizar: sueltas, la página desliza
-- lo que mide la cabecera y la banda se va debajo de ella, que es opaca.
--
-- __La cabecera se pliega y la banda no__: 'headerToggle' abre y cierra la primera
-- y arranca abierta. El botón se monta antes que ella porque el 'Event' que emite
-- es lo que alimenta su estado, y no por dónde salga en pantalla.
--
-- __El refresco del directo lo monta la página y no la tarjeta__ ('Widgets.Live.livePoll'):
-- las capas están montadas a la vez y varias llevan Live Timing, así que una
-- petición por tarjeta saldría varias veces. Así comparten una sola.
--
-- __Es 'mdo' porque la cabecera lee de las capas__: «Restablecer» necesita saber si la
-- capa que se ve ya es la de fábrica, y «Cancelar» si alguna cambió desde que se entró
-- en la edición, y las capas se montan después de la cabecera.
--
-- __La sesión sale de la dirección__ (@?sesion=@): al abrir, cada vez que el navegador
-- vuelve atrás o adelante ('addressChanges') y al elegirla en la banda, que la escribe en
-- el historial ('pushAddress'); un paso que no la cambia no la vuelve a pedir.
--
-- __La temporada (@\/api\/season@) y la sesión que rueda se leen aquí__, una vez para el
-- selector y para «Control de carrera», «Tiempo» y el tiempo de la banda: esos tres piden
-- 'Common.Session.fetchedSession' y, elegida la que rueda, se ven como el directo, con su
-- diferido.
--
-- __El atajo para destacar es uno para toda la página__ (2026-11-24 (l)): arranca de lo
-- guardado, cambia con cada sigla que se pulsa en cualquier capa y se guarda al cambiar,
-- aparte de los layouts.
dashboardPage :: MonadWidget t m => m ()
dashboardPage = divClass "page page--dashboard" $ mdo
  toggleClick <- headerToggle
  openDyn     <- toggle True toggleClick
  url         <- getLocationUrl
  moved       <- addressChanges
  let chosen = attachWithMaybe (\cur k -> if k == cur then Nothing else Just k) (current session) picked
  performEvent_ (liftJSM . pushAddress <$> chosen)
  session     <- holdUniqDyn =<< holdDyn (sessionFromUrl url) (leftmost [chosen, sessionFromUrl <$> moved])
  saved       <- liftJSM (readStored delayKey)
  savedMode   <- liftJSM (readStored delayModeKey)
  let initial = choiceOnOpen url saved savedMode
  savedBlend  <- liftJSM (readStored blendStoreKey)
  savedShort  <- liftJSM (readStored shortcutKey)
  pb          <- getPostBuild
  when (isNothing (delayFromUrl url)) $
    performEvent_ (liftJSM (setAddress History.replaceState (delayQuery (choiceDelay initial))) <$ pb)
  poll        <- livePoll
  chosenP     <- chosenPoll session
  owned       <- readOwnLayouts <$> liftJSM (readStored layoutsKey)
  atOpen      <- mapM (\l -> (,) (layoutId l) <$> liftJSM (readSaved l)) (mapMaybe ownLayout owned)
  let unfit i = lookup i atOpen == Just Unfit
      keyed os = [((n, ownId o), o) | (n, o) <- zip [0 :: Int ..] os]
  asked       <- fetchJson (seasonPath <$ pb)
  season      <- holdDyn [] (fromMaybe [] <$> asked)
  start       <- liftIO getCurrentTime
  minute      <- tickLossyFromPostBuildTime 60
  now         <- holdDyn (seconds start) (seconds . _tickInfo_lastUTC <$> minute)
  (layouts, layoutDyn, live, polled, edit, picked, blend) <- divClass "top-bar" $ mdo
    (tabs, active, blendNow, editing) <-
      dashboardHeader (blendOnOpen savedBlend) openDyn owned unfit shownAtFactory anyMoved shownCounts activeCards activeShown fromCanvas
    performEvent_ (liftJSM . writeStored blendStoreKey . blendKey <$> updated blendNow)
    delay   <- holdDyn (choiceDelay initial) (choiceDelay <$> updated choice)
    performEvent_ (liftJSM . rememberDelay <$> updated choice)
    delayed <- delayedLive never delay poll
    liveKey <- holdUniqDyn (rollingKey <$> now <*> season <*> (sessionOf <$> lvPoll delayed))
    nowKey  <- holdUniqDyn (rollingKey <$> now <*> season <*> (sessionOf <$> poll))
    let rolling = (\a b -> [a, b]) <$> nowKey <*> liveKey
    chosenV <- delayedLive (() <$ updated session) (chosenDelay <$> session <*> rolling <*> delay) chosenP
    fetched <- holdUniqDyn (fetchedSession <$> session <*> liveKey)
    let shown       = shownView session delayed chosenV
        fetchedLive = shownView fetched delayed chosenV
    (p, choice) <- sessionBand initial openDyn (deferrable <$> session <*> rolling) session now season liveKey (lvPoll delayed) (lvPoll shown)
                     (lvAge shown) fetched fetchedLive
    pure (tabs, active, shown, (fetched, fetchedLive), editing, p, blendNow)
  (fromCanvas, mounted) <- elDynClass "div" (canvasClass <$> openDyn <*> editOn edit) $ do
    picks <- emptyCanvas (Map.null <$> layouts)
    ms <- listHoldWithKey (Map.fromList (keyed owned)) (keyChanges layouts) $ \_ o ->
      case ownLayout o of
        Nothing -> pure Nothing
        Just l  -> do
          r <- liftJSM (readSaved l)
          Just <$> layer blend session live polled layoutDyn edit shortcut l r
    pure (picks, ms)
  let layers = Map.mapMaybe id <$> mounted
  shortcut    <- holdDyn (shortcutFromStored savedShort)
                   (switchDyn (leftmost . map layerShortcut . Map.elems <$> layers))
  performEvent_ (liftJSM . writeStored shortcutKey . storedShortcut <$> updated shortcut)
  let ofActive none pick = join $
        (\a ls -> maybe (constDyn none) pick
                    (listToMaybe [s | ((_, i), s) <- Map.toList ls, Just i == a]))
          <$> layoutDyn <*> layers
      shownAtFactory  = ofActive True layerAtFactory
      shownCounts     = ofActive (0, 0) layerCounts
      activeCards     = ofActive [] layerCards
      activeShown     = ofActive Nothing (fmap Just . layerShown)
      anyMoved = join (fmap or . traverse layerMoved . Map.elems <$> layers)
  pure ()
  where
    seconds :: UTCTime -> Int
    seconds = floor . utcTimeToPOSIXSeconds

    -- __El lienzo dice si la cabecera está plegada y si se está editando__, para
    -- quien necesite saberlo desde la hoja de estilos. Lo plegado hoy no lo lee
    -- nadie: lo leía la muesca de la esquina, y la banda se la quitó de encima al
    -- bajar las tarjetas fuera del alcance del botón. Se conserva con el resto de
    -- ese mecanismo. Lo editado lo leen los bordes, la ⠿ del título y «⇄».
    --
    -- __Va aquí y no en @.page--dashboard@__ para no atar un nudo: el botón que
    -- produce el 'Event' es hijo de la página, así que una clase dinámica en
    -- ella tendría que leer algo que se define dentro de ella misma. El lienzo
    -- se monta después del botón y del estado, y el valor ya está en la mano.
    canvasClass open editing =
      T.unwords $
        ["canvas"]
          <> ["canvas--header-hidden" | not open]
          <> ["canvas--editing" | editing]

-- | Escribe en el historial la dirección con esa sesión ('Common.Session.queryWith'), sin
-- recargar; 'Nothing' la quita.
pushAddress :: Maybe SessionKey -> JSM ()
pushAddress k = setAddress History.pushState (queryWith k)

-- | El diferido elegido: el que está en vigor a la dirección, en su sitio y sin una entrada
-- más en «atrás» ('Common.Shown.delayQuery'), y el número y el modo al navegador
-- ('Common.Shown.delayKey', 'Common.Shown.delayModeKey').
rememberDelay :: DelayChoice -> JSM ()
rememberDelay c = do
  setAddress History.replaceState (delayQuery (choiceDelay c))
  writeStored delayKey (formatClock ClockCompact (dcSeconds c))
  writeStored delayModeKey (storedMode (dcMode c))

-- | Cambia la query de la dirección con @f@, sin recargar, con @write@:
-- 'History.pushState' la añade al historial y 'History.replaceState' la cambia en su sitio.
setAddress :: (DOM.History -> DOM.JSVal -> Text -> Maybe Text -> JSM ()) -> (Text -> Text) -> JSM ()
setAddress write f = do
  win    <- DOM.currentWindowUnchecked
  loc    <- Window.getLocation win
  path   <- Location.getPathname loc
  search <- Location.getSearch loc
  hist   <- Window.getHistory win
  write hist jsNull "" (Just (path <> f search))

-- | La dirección de la página cada vez que el navegador vuelve atrás o adelante en su
-- historial (@popstate@).
addressChanges :: MonadWidget t m => m (Event t Text)
addressChanges = do
  win <- liftJSM DOM.currentWindowUnchecked
  wrapDomEvent win (`DOM.on` DOM.popState) (Location.getHref =<< Window.getLocation win)

-- | Botón que pliega y despliega la cabecera. __Es hermano de ella y no hijo__,
-- que es lo único que le permite seguir visible cuando ella no lo está: metido
-- dentro, plegar la cabecera se lo llevaría por delante y no habría forma de
-- traerla de vuelta.
--
-- Por eso también es lo primero que se monta, antes que la propia cabecera: el
-- 'Event' que emite es lo que alimenta el @Dynamic t Bool@ que ella consume, así
-- que el orden evita el ciclo y con él el 'RecursiveDo' que 'Widgets.Comparison'
-- sí necesita.
--
-- Clase propia y no @switcher__btn@ —no conmuta entre alternativas, abre y
-- cierra—, pero el __aspecto__ lo comparte con los switchers en la hoja de
-- estilos, que es lo que 2026-08-21 (c) unificó.
headerToggle :: DomBuilder t m => m (Event t ())
headerToggle = do
  (e, _) <- elClass' "button" "header-toggle" $ text "☰"
  pure (domEvent Click e)

-- | La cabecera: título, conmutación de layouts, el modo edición, la mezcla de las dos
-- tintas de cada curva, que se pliegan __juntos__ (2026-09-07).
-- Devuelve las pestañas, el layout activo, la mezcla y si se está editando, porque viven
-- dentro; las pestañas arrancan en @owned@ y la mezcla en @initialBlend@. @atFactoryNow@ y
-- @movedNow@ dicen si el layout que se ve ya es el de fábrica y si algo cambió desde que se entró en la edición, para que
-- «Restablecer» y «Cancelar» no pregunten en balde; @countsNow@, cuántos grupos y emparejados
-- tiene, para que «Restablecer» diga cuántos quita; @cardsNow@, sus tarjetas, para que «+ Widget ▾»
-- diga cuáles caben; @shownNow@, lo que enseña, para que su copia salga con eso.
--
-- __Se pliega con una clase y no desmontando__, y la diferencia importa: con
-- 'dyn' el contenido se re-monta en cada cambio, así que 'layoutSwitcher'
-- perdería su layout activo y __volvería al primero__ cada vez que se
-- desplegara. Con 'elDynClass' el DOM se queda montado y solo cambia si se pinta;
-- por lo mismo, plegarla no saca de la edición.
dashboardHeader :: MonadWidget t m
                => Blend -> Dynamic t Bool -> [OwnLayout] -> (LayoutId -> Bool) -> Dynamic t Bool
                -> Dynamic t Bool -> Dynamic t (Int, Int) -> Dynamic t [WidgetConfig] -> Dynamic t (Maybe Shown)
                -> Event t Template
                -> m (Dynamic t (Map (Int, LayoutId) OwnLayout), Dynamic t (Maybe LayoutId), Dynamic t Blend, Edit t)
dashboardHeader initialBlend openDyn owned unfit atFactoryNow movedNow countsNow cardsNow shownNow fromCanvas =
  elDynClass "div" (headerClass <$> openDyn) $ do
    el "h1" $ text "F1 Functional Dashboard"
    divClass "dashboard-header__controls" $ do
      (tabs, active, edit) <- layoutSwitcher owned unfit atFactoryNow movedNow countsNow cardsNow shownNow fromCanvas
      blend <- divClass "dashboard-header__options" $ blendField initialBlend
      pure (tabs, active, blend, edit)
  where
    headerClass open
      | open      = "dashboard-header"
      | otherwise = "dashboard-header dashboard-header--hidden"

-- | El desplegable de la mezcla, nativo, con las tres en el orden de
-- 'Common.Blend.blendsInOrder'; arranca en @initial@. Vale para todas las gráficas
-- (2026-11-20 (z) y (ab)).
blendField :: MonadWidget t m => Blend -> m (Dynamic t Blend)
blendField initial = elClass "label" "blend-field" $ do
  elClass "span" "blend-field__label" $ text "Mezcla"
  let cfg = def
        & selectElementConfig_initialValue .~ blendKey initial
        & selectElementConfig_elementConfig . elementConfig_initialAttributes
            .~ ("class" =: "car-selector__select blend-field__select")
  (sel, _) <- selectElement cfg $ forM_ blendsInOrder $ \b ->
    elAttr "option" ("value" =: blendKey b) $ text (blendLabel b)
  pure (fromMaybe initial . blendFromKey <$> _selectElement_value sel)

-- | El control Directo/Diferido de la banda, que arranca en @initial@: un clic cambia de
-- modo en toda la página (2026-12-02 (t)); el número se ve siempre y se recuerda. Pulsar
-- el modo ya marcado no cambia nada.
--
-- @canDefer@ dice si hay directo que diferir. Sin él el control se atenúa y lo explica en
-- su @title@, pero sigue marcando el modo vigente y los clics siguen cambiándolo: se
-- guarda y se aplica en cuanto hay directo.
--
-- El ✎ cambia el número (2026-12-02 (t) y (y)): el segundo segmento pasa a una caja con el
-- número vigente, enfocada y seleccionada, y tras el grupo se dice qué hacen las teclas.
-- Enter, o salir de la caja, aplica un número mayor que 0 y pasa a Diferido; Esc, 0 o lo
-- que 'readDelay' no lea cierran la caja sin cambiar nada.
delaySwitch :: MonadWidget t m => Dynamic t Bool -> DelayChoice -> m (Dynamic t DelayChoice)
delaySwitch canDefer initial = mdo
  choice  <- holdUniqDyn =<< foldDyn ($) initial
               (leftmost [(\m c -> c {dcMode = m}) <$> picked, typed <$> fmapMaybe id closed])
  editing <- holdDyn False (leftmost [True <$ editClicks, False <$ closed])
  (picked, editClicks, closed) <- elDynAttr "span" (switchAttrs <$> canDefer) $ do
    (liveBtn, _) <- elDynAttr' "button" (btnAttrs DelayLive <$> choice) $ do
      elClass "span" "delay-switch__dot" blank
      text "Directo"
    segs <- widgetHold (deferredSegment choice) (segment choice <$> updated editing)
    let pick (d, _, _) = d
        edit (_, e, _) = e
        shut (_, _, s) = s
    pure ( leftmost [DelayLive <$ domEvent Click liveBtn, DelayDeferred <$ switchDyn (pick <$> segs)]
         , switchDyn (edit <$> segs)
         , gate (current editing) (switchDyn (shut <$> segs)) )
  dyn_ $ ffor editing $ \typing -> when typing $
    elClass "span" "delay-switch__hint" $
      dynText (("Enter aplica · Esc deja " <>) . number <$> choice)
  pure choice
  where
    number = formatClock ClockCompact . dcSeconds
    typed n c = c {dcMode = DelayDeferred, dcSeconds = n}
    segment choice typing = if typing then delayEditor choice else deferredSegment choice
    deferredSegment choice = do
      (btn, _) <- elDynAttr' "button" (btnAttrs DelayDeferred <$> choice) $ do
        text "Diferido "
        elClass "span" "delay-switch__num" $ dynText (number <$> choice)
      (pen, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "delay-switch__btn delay-switch__edit"
                                      <> "title" =: "Cambiar el diferido") $ text "✎"
      pure (domEvent Click btn, domEvent Click pen, never)
    delayEditor choice = do
      shown <- sample (current choice)
      box <- elClass "span" "delay-switch__btn" $ do
        text "Diferido "
        inputElement $ def
          & inputElementConfig_initialValue .~ number shown
          & inputElementConfig_elementConfig . elementConfig_initialAttributes
              .~ ("class" =: "delay-switch__input" <> "size" =: "5" <> "aria-label" =: "Diferido (m:ss)")
      let raw = _inputElement_raw box
      mounted <- delay 0 =<< getPostBuild
      performEvent_ (liftJSM (focusWhenMounted raw) <$ mounted)
      keys   <- wrapDomEvent raw (`DOM.on` DOM.keyDown) $ do
                  k <- Key.getKey =<< DOM.event
                  v <- Input.getValue raw
                  pure (k :: Text, v)
      leaves <- wrapDomEvent raw (`DOM.on` DOM.blur) (Input.getValue raw)
      let positive = mfilter (> 0) . readDelay
          enter    = snd <$> ffilter ((== "Enter") . fst) keys
          escape   = ffilter ((== "Escape") . fst) keys
      pure (never, never, leftmost [positive <$> enter, Nothing <$ escape, positive <$> leaves])
    switchAttrs ok =
      "class" =: T.unwords (["delay-switch"] <> ["delay-switch--idle" | not ok])
        <> "role" =: "group" <> "aria-label" =: "Directo o diferido"
        <> "title" =: (if ok then "Un clic cambia toda la página"
                       else "La sesión terminó: no hay directo que diferir")
    btnAttrs m c =
      "type" =: "button"
        <> "class" =: T.unwords (["delay-switch__btn"] <> ["delay-switch__btn--on" | dcMode c == m])

-- | Enfoca la caja y selecciona su texto en cuanto está en la página; si en medio segundo
-- no llega a estarlo, no hace nada.
focusWhenMounted :: DOM.HTMLInputElement -> JSM ()
focusWhenMounted box = go (50 :: Int)
  where
    go n = do
      mounted <- Node.getIsConnected box
      if mounted
        then DOM.focus box >> Input.select box
        else when (n > 0) (liftIO (threadDelay 10000) >> go (n - 1))

-- | La banda que dice __de qué sesión__ habla la página, y no una tarjeta
-- (2026-09-15 (h)).
--
-- No se desmonta cuando no hay sesión: el lienzo descuenta su alto (2026-09-15 (j)),
-- y una banda que apareciera y desapareciera movería las tarjetas. Sin sesión se
-- queda vacía, que es lo que la hoja de estilos espera.
--
-- Recibe el pliegue porque con la cabecera plegada el botón le cae encima y tiene
-- que cederle sitio; quién lo hace y cuánto, lo dice la hoja.
--
-- Tiene dos aspectos, tarjeta y barra, con su mando; el 'mdo' es porque la clase del
-- contenedor depende de un 'Event' que nace dentro de él. El aspecto no sobrevive a
-- recargar (2026-09-15 (n)).
--
-- Enseña la última sesión que vino con nombre, no la de la última respuesta
-- ('Common.Shown.keepLast', 2026-09-22 (b)); al elegir otra, la olvida.
--
-- Un solo tic de un segundo mueve los dos relojes de la banda —la cuenta atrás y la
-- edad de lo conservado—, para que no se desincronicen.
--
-- Una sesión elegida que no existe lo dice a la izquierda, con su clave
-- ('Widgets.Live.Helper.missingTitle'); el aviso va en un @span@ con @hidden@ mientras
-- está vacío, para que sin él la banda no cambie.
--
-- __El título es el selector__ ('sessionPicker'): devuelve cada sesión que se elige en él.
-- Le pasa la hora (segundos desde 1970, al minuto), la temporada y la que rueda.
--
-- Con una sesión elegida y el directo rodando, el aviso «● EN DIRECTO: … [Volver]» ocupa el
-- sitio de la cuenta atrás (2026-11-13 (l); 'Widgets.Live.Helper.liveAside'), leído de
-- @live@, el directo con su diferido. «Volver» se devuelve como «Ahora» ('Nothing').
--
-- Tras el estado, el tiempo de la pista ('Widgets.Weather.weatherBand') de la sesión que
-- pide «Tiempo» (@fetched@, 'Common.Session.fetchedSession') con su directo y su diferido
-- (@fetchedLive@).
--
-- Antes de «Ver como barra», el control Directo/Diferido ('delaySwitch'), que arranca en
-- @initial@ y se atenúa si @canDefer@ es falso; se devuelve con la sesión elegida.
sessionBand :: MonadWidget t m
            => DelayChoice -> Dynamic t Bool -> Dynamic t Bool -> Dynamic t (Maybe SessionKey) -> Dynamic t Int
            -> Dynamic t [SeasonRace] -> Dynamic t (Maybe SessionKey) -> Dynamic t (Poll (Sourced LiveTable))
            -> Dynamic t (Poll (Sourced LiveTable)) -> Dynamic t (Maybe Int)
            -> Dynamic t (Maybe SessionKey) -> LiveView t
            -> m (Event t (Maybe SessionKey), Dynamic t DelayChoice)
sessionBand initial openDyn canDefer session instant season liveKey live poll lag fetched fetchedLive = mdo
  tick    <- tickLossyFromPostBuildTime 1
  day     <- localTimeOfDay tick
  let arrived = sessionOf <$> ffilter (isJust . landed) (updated poll)
  -- Al volver al directo la llegada cae en el mismo frame que el cambio: primero se olvida
  -- lo anterior y luego se guarda lo que llega.
  kept    <- foldDyn ($) keptNothing $
               mergeWith (\forget keep -> keep . forget) [const keptNothing <$ updated session, keepLast <$> arrived]
  age     <- sessionAge tick arrived
  title   <- holdUniqDyn (maybe "" sessionTitle . keptValue <$> kept)
  missing <- holdUniqDyn (missingTitle <$> session <*> poll)
  aside   <- holdUniqDyn (liveAside <$> session <*> live)
  reading <- holdUniqDyn ((\k -> siState =<< keptValue k) <$> kept)
  track   <- holdUniqDyn ((\k -> siTrack =<< keptValue k) <$> kept)
  next    <- countdown tick lag (shownNext . fmap srcValue . pollShown <$> poll)
  restart <- ticked Nothing (fmap . countdownAfter) tick lag
               ((siCountdown =<<) . sessionOf <$> poll)
  clock   <- sessionClock tick ((shownClock =<<) . sessionOf <$> poll)
  let laps = (siLaps =<<) . sessionOf <$> poll
      restartText = (\d -> fmap (countdownText d)) <$> day <*> restart
  asCard  <- toggle True lookClick
  (lookClick, picked, choice) <- elDynClass "div" (bandClass <$> openDyn <*> asCard) $ do
    p <- sessionPicker session instant season liveKey title
    elDynAttr "span" (missingAttrs <$> missing) $ dynText missing
    sessionState reading track restartText (keptStale <$> kept) age
    weatherBand fetched fetchedLive
    elDynAttr "span" (shownUnless "session-band__next" . isJust <$> aside) $
      dynText (bandRight <$> day <*> next <*> laps <*> clock)
    back <- elDynAttr "span" (shownUnless "session-band__live" . isNothing <$> aside) $ do
      elClass "span" "session-band__live-text" $ do
        elClass "span" "session-band__live-dot" $ text "●"
        text " "
        el "b" $ text "EN DIRECTO:"
        text " "
        dynText (fromMaybe "" <$> aside)
      (b, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "session-band__back") $ text "Volver"
      pure (domEvent Click b)
    c <- delaySwitch canDefer initial
    l <- lookSwitch asCard
    pure (l, leftmost [p, Nothing <$ back], c)
  pure (picked, choice)
  where
    shownUnless cls hide = "class" =: cls <> (if hide then "hidden" =: "" else mempty)

    bandClass open card =
      T.unwords $
        ["session-band", lookClass card]
          <> ["session-band--header-hidden" | not open]

    lookClass card
      | card      = "session-band--card"
      | otherwise = "session-band--bar"

    missingAttrs t =
      "class" =: "session-band__missing" <> (if T.null t then "hidden" =: "" else mempty)

    -- El botón nombra __a dónde lleva__ y no dónde estás: leído sobre una banda
    -- que ya se ve, «barra» a secas no dice si es lo que hay o lo que habrá.
    lookSwitch :: MonadWidget t m => Dynamic t Bool -> m (Event t ())
    lookSwitch card = do
      (e, _) <- elClass' "button" "switcher__btn session-band__look" $
                  dynText (lookLabel <$> card)
      pure (domEvent Click e)

    lookLabel card
      | card      = "Ver como barra"
      | otherwise = "Ver como tarjeta"

-- | El selector de sesión: el título de la banda como botón y, al pulsarlo, la lista por
-- gran premio de la temporada @season@ a la hora @instant@ (segundos desde 1970), con «Ahora»
-- arriba (2026-11-17 (o)). Devuelve cada elección: 'Nothing' es «Ahora», sin sesión elegida.
-- La lista se cierra al elegir, con Escape y al pulsar fuera de ella.
--
-- La sesión que rueda, @liveKey@ ('Common.Session.rollingKey' del directo con su diferido),
-- lleva «●», y elegirla es elegir «Ahora». La lista solo se vuelve a montar cuando cambia.
sessionPicker :: MonadWidget t m
              => Dynamic t (Maybe SessionKey) -> Dynamic t Int -> Dynamic t [SeasonRace]
              -> Dynamic t (Maybe SessionKey) -> Dynamic t Text -> m (Event t (Maybe SessionKey))
sessionPicker session instant season liveKey title = elClass "div" "session-band__picker" $ mdo
  (btn, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "session-band__pick") $
                dynText ((<> " ▾") <$> (selectorLabel <$> title <*> session <*> season))
  outside <- clicksOutside ".session-band__picker"
  escape  <- escapeKeys
  open    <- foldDyn ($) False $ leftmost
               [ const False <$ leftmost [() <$ picked, outside, escape]
               , not <$ domEvent Click btn ]
  picked  <- elDynAttr "div" (panelAttrs <$> open) $ do
    elClass "p" "session-band__season" $ dynText (heading <$> season)
    (ahora, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "session-band__now") $
                    text "Ahora (lo último y el directo)"
    races   <- holdUniqDyn (selectorRaces <$> instant <*> session <*> liveKey <*> season)
    rows <- switchHold never =<< dyn (raceList <$> races)
    elClass "p" "session-band__legend" $
      text "rojo lleno = la elegida · ● = en directo · gris = aún no se ha corrido"
    pure (leftmost [Nothing <$ domEvent Click ahora, rows])
  pure picked
  where
    panelAttrs o = "class" =: "session-band__panel" <> (if o then mempty else "hidden" =: "")

    heading races = case concatMap raceSessions races of
      s : _ -> "Temporada " <> T.pack (show (skYear (ssnKey s))) <> " · la más reciente arriba"
      []    -> "Cargando la temporada…"

    raceList :: MonadWidget t m => [(SeasonRace, [SessionPick])] -> m (Event t (Maybe SessionKey))
    raceList races = leftmost <$> mapM raceRow races

    raceRow :: MonadWidget t m => (SeasonRace, [SessionPick]) -> m (Event t (Maybe SessionKey))
    raceRow (r, picks) =
      elClass "div" (rowClass picks) $ do
        elClass "span" "session-band__race-name" $
          text ("R" <> T.pack (show (raceRound r)) <> " " <> raceName r)
        leftmost <$> mapM pickButton picks

    -- La que rueda lleva «●» y pulsarla es «Ahora».
    pickButton :: MonadWidget t m => SessionPick -> m (Event t (Maybe SessionKey))
    pickButton p = do
      (b, _) <- elAttr' "button" (pickAttrs p) $ do
        when (spLive p) $ elClass "span" "session-band__live-dot" (text "●") >> text " "
        text (sessionCodeText (skCode (spKey p)))
      pure ((if spLive p then Nothing else Just (spKey p)) <$ domEvent Click b)

    pickAttrs p =
      "type" =: "button"
        <> "class" =: T.unwords (["session-band__code"] <> ["session-band__code--chosen" | spChosen p])
        <> (if spStarted p then mempty else "disabled" =: "")

    rowClass ps =
      T.unwords (["session-band__race"] <> ["session-band__race--chosen" | any spChosen ps])

-- | Cada Escape que se pulsa en la ventana.
escapeKeys :: MonadWidget t m => m (Event t ())
escapeKeys = do
  win  <- liftJSM DOM.currentWindowUnchecked
  keys <- wrapDomEvent win (`DOM.on` DOM.keyDown) (Key.getKey =<< DOM.event)
  pure (() <$ ffilter (== ("Escape" :: Text)) keys)

-- | En qué punto está la sesión y su pista ('bandPieces'), con la marca que la
-- califica y su aviso.
--
-- __Todo el DOM se monta una vez y solo cambian clases y texto__, sin 'dyn_'. Es
-- deliberado: el aviso guarda si está abierto, y re-montar lo cerraría cada vez que
-- cambiara el estado. De paso es lo único de Reflex que se puede escribir sin verlo
-- compilar y seguir estando seguro de lo que hace. Por eso las piezas van en __dos
-- huecos fijos__ —las que 'bandPieces' puede dar—, cada uno con su palabra y su
-- bandera, y lo que no toca se queda vacío o escondido.
--
-- __El botón es la etiqueta entera y no solo los asteriscos.__ Un carácter es un
-- blanco de un par de milímetros en un teléfono, que es justo donde el aviso solo
-- puede abrirse pulsando.
--
-- __Sin estado no hay palabra, pero el hueco se monta igual__: la banda tiene alto
-- fijo y el lienzo lo descuenta, así que lo que aparece y desaparece mueve las
-- tarjetas. Sobre una sesión conservada sin estado, los dos asteriscos salen solos
-- y son el ancla del aviso.
--
-- __Quién responde al dedo lo decide si hay aviso y no qué estado es__: con dos
-- marcas posibles, preguntar por una de ellas dejaría la otra inerte.
sessionState :: MonadWidget t m
             => Dynamic t (Maybe StateReading)
             -> Dynamic t (Maybe TrackCondition)
             -> Dynamic t (Maybe Text)
             -> Dynamic t Bool
             -> Dynamic t Int
             -> m ()
sessionState reading track restart stale age = do
  note <- holdUniqDyn (bandNote <$> ageWhenStale <*> (isDerived <$> reading))
  pieces <- holdUniqDyn (bandPieces <$> (fmap srState <$> reading) <*> track <*> restart)
  (markEl, _) <-
    elDynClass' "button" (stateClass <$> note) $ do
      piece (listToMaybe <$> pieces)
      dynText (pieceSeparator <$> pieces)
      piece (listToMaybe . drop 1 <$> pieces)
      dynText (bandMark <$> stale <*> reading)
  noteOpen <- toggle False (domEvent Click markEl)
  elDynClass "span" (noteClass <$> noteOpen <*> note) $ dynText note
  where
    -- Un hueco: la bandera, escondida si no la hay, y la palabra, vacía si no la hay.
    piece :: MonadWidget t m => Dynamic t (Maybe BandPiece) -> m ()
    piece p = do
      elDynAttr "span" (flagAttrs . pieceFlag <$> p) blank
      dynText (pieceWord <$> p)

    flagAttrs Nothing  = "class" =: "session-band__flag session-band__flag--none"
    flagAttrs (Just f) =
      "class" =: ("session-band__flag session-band__flag--" <> flagClass f)
        <> "title" =: flagName f

    flagClass YellowFlag    = "yellow"
    flagClass RedFlag       = "red"
    flagClass ChequeredFlag = "chequered"

    -- La edad solo se dice de lo conservado: sobre lo que acaba de llegar sería
    -- cierta y no significaría nada.
    ageWhenStale = (\s n -> if s then Just n else Nothing) <$> stale <*> age

    stateClass n = T.unwords $
      ["session-band__state"] <> ["session-band__state--noted" | hasNote n]

    noteClass open n = T.unwords $
      ["session-band__note"] <> ["session-band__note--open" | open && hasNote n]

    hasNote = not . T.null

-- | Cuántos segundos hace que llegó una respuesta que nombraba su sesión.
--
-- __Es la edad del nombre que se está leyendo, no la del corte__: se pone a cero
-- con cada llegada que trae sesión, así que en régimen normal oscila entre cero y
-- el periodo de la página, y durante un hueco sigue subiendo desde ahí.
--
-- __Una llegada gana al tic si caen en el mismo frame__, por el mismo criterio que
-- 'countdown': lo que acaba de llegar manda sobre lo que el navegador contó.
sessionAge :: MonadWidget t m
           => Event t TickInfo -> Event t (Maybe SessionInfo) -> m (Dynamic t Int)
sessionAge tick arrived =
  foldDyn ($) 0 $
    leftmost [const 0 <$ ffilter isJust arrived, (+ 1) <$ tick]

-- | La cuenta atrás de la derecha de la banda, descontada en el navegador ('ticked').
--
-- __Arranca en 'NextUnknown'__ porque antes de la primera respuesta eso es lo cierto,
-- y es además lo que la banda pinta como «todavía no se sabe».
countdown :: MonadWidget t m
          => Event t TickInfo -> Dynamic t (Maybe Int) -> Dynamic t UpNext
          -> m (Dynamic t UpNext)
countdown = ticked NextUnknown catchUp

-- | Una cuenta que llega en la respuesta, descontada en el navegador: @after k@ es la
-- misma cuenta @k@ segundos después.
--
-- __Un tic de un segundo sobre un refresco de diez__, que son los dos relojes de
-- esta página y no se estorban: cada respuesta reinicia la cuenta al valor que el
-- backend resolvió, y entre respuestas baja sola. Sin esto el número saltaría de
-- diez en diez y «la cuenta atrás cuenta» dejaría de poder comprobarse mirando.
--
-- __El 'holdUniqDyn' no es una optimización, es lo que impide que el número suba.__
-- El estado del refresco cambia dos veces por ciclo —al pedir y al llegar— y solo la
-- segunda trae valor nuevo; sin filtrar, el «al pedir» reiniciaría la cuenta al valor
-- de la respuesta anterior y el número saltaría diez segundos hacia atrás cada diez
-- segundos.
--
-- __Una respuesta gana al tic si caen en el mismo frame__ ('leftmost' con el valor
-- servido delante): lo que el backend resolvió manda sobre lo que el navegador
-- descontó.
--
-- __Cada valor servido entra a la hora del calendario__: se le descuenta la edad de
-- lo enseñado (@after@), leída en el mismo frame ('attachPromptlyDynWith'), porque
-- con @current@ sería la del valor anterior.
--
-- __El tic entra por argumento y no se crea aquí__: es el mismo que cuenta la edad
-- de lo conservado, y dos relojes de un segundo se separarían con el tiempo.
ticked :: (MonadWidget t m, Eq a)
       => a -> (Int -> a -> a)
       -> Event t TickInfo -> Dynamic t (Maybe Int) -> Dynamic t a
       -> m (Dynamic t a)
ticked initial after tick lag served = do
  fresh <- holdUniqDyn served
  foldDyn ($) initial $
    leftmost [ attachPromptlyDynWith (\a v -> const (after (fromMaybe 0 a) v)) lag (updated fresh)
             , after 1 <$ tick
             ]

-- | Los segundos del día en la hora local del navegador, al ritmo del tic: con lo
-- que 'Common.Types.countdownText' pone la hora del final de una cuenta.
--
-- __La zona se lee una vez, al montar__, del propio navegador: el @time@ del backend
-- JavaScript de GHC no la sabe leer.
localTimeOfDay :: MonadWidget t m => Event t TickInfo -> m (Dynamic t Int)
localTimeOfDay tick = do
  offset <- liftJSM (eval ("new Date().getTimezoneOffset()" :: Text) >>= valToNumber)
  start  <- liftIO getCurrentTime
  now    <- holdDyn start (_tickInfo_lastUTC <$> tick)
  let behind = round (offset * 60) :: Int
  pure ((\t -> (floor (utctDayTime t) - behind) `mod` 86400) <$> now)

-- | El reloj de la sesión que llega en la respuesta, descontado en el navegador con
-- el mismo reparto que 'countdown': cada valor servido nuevo manda, y entre uno y
-- otro baja con el tic si el feed dice que corre ('Common.Types.tickClock').
sessionClock :: MonadWidget t m
             => Event t TickInfo -> Dynamic t (Maybe SessionClock)
             -> m (Dynamic t (Maybe SessionClock))
sessionClock tick served = do
  fresh <- holdUniqDyn served
  foldDyn ($) Nothing $
    leftmost [const <$> updated fresh, fmap tickClock <$ tick]

-- | La capa de un layout: sus widgets, del tamaño del lienzo. Se monta una vez y se
-- oculta mientras su layout no es el activo, así que cambiar de layout no
-- reconstruye nada y cada layout conserva lo suyo, scroll incluido
-- (2026-09-29 (j)). Pulsar el layout activo no cambia nada.
--
-- Al volver a enseñarse avisa a sus widgets; lo usa Lap Comparison, que mide su
-- ancho y oculta mide 0.
--
-- __Cada capa lleva su layout y su arrastre__ ('Common.Carry'): en edición, una
-- tarjeta se coge por el título y lo que se pinta lo dice 'scene'. Mover no vuelve a
-- montar nada: solo cambian el estilo y la clase de los slots.
--
-- __Las tarjetas se montan desde el tablero, por su id__ ('Pages.Dashboard.Helper.cardKeys'):
-- la que aparece en él se monta, la que desaparece se desmonta y las demás no se vuelven a
-- montar. Las de fábrica, en su orden, y las otras tras ellas. En edición, «+ Widget ▾» mete
-- una en la capa que se ve ('Pages.Dashboard.Helper.addCard') y la ✕ de cada tarjeta la saca
-- y olvida lo suyo; con una sola tarjeta, su ✕ va deshabilitada. Una tarjeta que se monta
-- (también la que vuelve con «Cancelar» o «Restablecer») arranca con lo de su Lap Comparison y
-- sus columnas de ese momento ('Pages.Dashboard.Helper.cardStart').
--
-- Arranca de lo guardado si encaja ('Common.Saved.restoreLayout') y si no, del de
-- fábrica, con los rectángulos, lo de cada Lap Comparison (lado, banda y modo), las
-- columnas de cada Live Timing, Pilotos y Constructores y los grupos. Al terminar la edición
-- guarda lo que se ve, esté activa o no, y al cancelarla vuelve a como estaba al entrar, sin
-- guardar; «Restablecer» devuelve al de fábrica solo la activa, Lap Comparison, columnas y
-- grupos incluidos, y se guarda al terminar como lo demás. Fuera de la edición, lo que se
-- turna en Lap Comparison y las columnas de las tablas se guardan al momento, salvo si lo
-- guardado no encajó: eso espera al siguiente «Terminar».
--
-- __Los emparejados__ ('Common.Pair') se guardan, se cancelan y se restablecen como los
-- grupos. En edición, el eslabón de una junta empareja las dos tarjetas (alineadas con
-- 'Common.Pair.alignColumns'; si no se puede, el clic no hace nada) o las separa. El
-- separador de dos emparejadas mueve su junta mientras se lleva
-- ('Pages.Dashboard.Helper.stepJunction'): soltar la deja ahí y Esc vuelve a como estaba al
-- cogerlo. Coger una emparejada por su cabecera la despega de todos sus emparejados y la
-- mueve como a cualquier otra; Esc se los devuelve. Tras cada cambio del tablero se deshacen
-- los que dejan de tocarse ('Common.Pair.keepPaired').
--
-- @shortcut@ es el atajo para destacar de la página; la capa no lo guarda ni lo toca al
-- restablecer, cancelar o terminar: solo devuelve cada atajo nuevo que piden sus tarjetas.
layer :: MonadWidget t m
      => Dynamic t Blend -> Dynamic t (Maybe SessionKey) -> LiveView t -> (Dynamic t (Maybe SessionKey), LiveView t)
      -> Dynamic t (Maybe LayoutId) -> Edit t -> Dynamic t [Text] -> Layout -> Restored
      -> m (LayerState t)
layer blend session live polled layoutDyn edit shortcut l restored = mdo
  active <- holdUniqDyn ((== Just (layoutId l)) <$> layoutDyn)
  let revealed = () <$ ffilter id (updated active)
      held     = isJust . boardCarry <$> board
      factory  = factoryShown l
      begin    = case restored of
        FromSaved s -> s
        _           -> factory
      reset    = gate (current active) (editReset edit)
      added    = gate (current active) (editAdd edit)
      undone   = tag (current entry) (editCancel edit)
      dropped  = attachWithMaybe droppable (current (boardLayout <$> board)) (gate (current (editOn edit)) closed)
      startOf w s = cardStart (shownControls s) (shownTableColumns s) (widgetId w)
      putControl w = leftmost [defaultControl <$ reset, fst . startOf w <$> undone]
      putColumns w = leftmost [Nothing <$ reset, snd . startOf w <$> undone]
      outside  =(\editing waits -> not editing && not waits) <$> editOn edit <*> unfitWaits
      keyed    = cardKeys (map widgetId (widgets l))
      cards    = keyed . boardLayout <$> board
  entry <- holdDyn begin (tag (current saved) (ffilter id (updated (editOn edit))))
  unfitWaits <- holdDyn (restored == Unfit) (False <$ editFinish edit)
  carrying <- liftIO (newIORef False)
  pb       <- getPostBuild
  asked    <- fetchJson (seasonPath <$ pb)
  season   <- holdDyn [] (fromMaybe [] <$> asked)
  opened   <- liftIO getCurrentTime
  viewed   <- holdUniqDyn
                ((\chosen ss info -> maybe (latestStartedKey (floor (utcTimeToPOSIXSeconds opened)) ss info) Just chosen)
                   <$> session <*> season <*> (sessionOf <$> lvPoll live))
  circuit  <- fetchJson (circuitSeasonsPathFor . fmap renderSessionKey <$> leftmost [updated viewed, tag (current viewed) pb])
  rounds   <- holdDyn [] (fromMaybe [] <$> circuit)
  let ctx = GroupContext
        { gcEditing = editOn edit
        , gcGroups  = groups
        , gcCards   = boardLayout <$> board
        , gcSession = session
        , gcLive    = sessionOf <$> lvPoll live
        , gcViewed  = viewed
        , gcRounds  = rounds
        , gcShortcut = shortcut
        }
  -- Antes de montar las tarjetas: cada una lee de aquí, al montarse, con qué arranca.
  controls <- foldDyn ($) (shownControls begin) $ leftmost
                [ const (shownControls factory) <$ reset
                , const . shownControls <$> undone
                , forgetCard <$> dropped
                , Map.union <$> turns
                ]
  columns <- foldDyn ($) (shownTableColumns begin) $ leftmost
                [ const (shownTableColumns factory) <$ reset
                , const . shownTableColumns <$> undone
                , forgetCard <$> dropped
                , (\m cur -> Map.foldrWithKey (\k v -> Map.alter (const v) k) cur m) <$> reordered
                ]
  (layerEl, (presses, turns, groupEdits, toggled, closed, reordered, linkClicks, stripDowns)) <- elDynClass' "div" (layerClass <$> active <*> (isJust <$> junction)) $ do
    outs <- listHoldWithKey (keyed (shownCards begin))
              (ffilter (not . Map.null) (attachWith cardChanges (current cards) (updated cards)))
              (\_ w -> do
                 (control, cols) <- sample (cardStart <$> current controls <*> current columns <*> pure (widgetId w))
                 slot blend session live polled revealed control (putControl w) cols (putColumns w) lone ctx shown w)
    targetOutline shown
    pairOutlines (sceneCards <$> shown) pairs
    downs <- pairStrips (fmap holdPair <$> junction) (loose <$> board) pairs
    links <- pairLinks (loose <$> board) pairs
    handled <- pairHandleButtons (sceneCards <$> shown) pairs
    let joined f = switchDyn (f . Map.elems <$> outs)
    pure ( leftmost [joined (\os -> leftmost [p | (p, _, _, _, _, _) <- os]), handled]
         , joined (\os -> mconcat [t | (_, t, _, _, _, _) <- os])
         , joined (\os -> leftmost [g | (_, _, g, _, _, _) <- os])
         , joined (\os -> leftmost [s | (_, _, _, s, _, _) <- os])
         , joined (\os -> leftmost [c | (_, _, _, _, c, _) <- os])
         , joined (\os -> mconcat [r | (_, _, _, _, _, r) <- os])
         , links
         , downs )
  let linked = attachWithMaybe pairOrSplit ((,) <$> current (boardLayout <$> board) <*> current pairs)
                 (gate (current (editOn edit)) linkClicks)
      pairOrSplit (ws, ps) p
        | p `elem` ps = Just (filter (/= p) ps, ws)
        | otherwise   = (\ws' -> (p : ps, ws')) <$> alignColumns ws (p : ps)
  let edited = attachWith (\(gs, ws) (wid, e) -> applyGroupEdit wid e (gs, ws))
                 ((,) <$> current groups <*> current (boardLayout <$> board)) groupEdits
  pressed <- performEvent (measure layerEl <$> gate (current (editOn edit)) presses)
  hands   <- windowHands carrying
  performEvent_ (liftIO . writeIORef carrying <$> updated ((||) <$> held <*> (isJust <$> junction)))
  stripPressed <- performEvent (measureStrip layerEl <$> gate (current (editOn edit)) stripDowns)
  let grabbed = attachWithMaybe (\(ws, ps, j) (p, at, size) -> if isJust j then Nothing else grabJunction ws ps p at size)
                  ((,,) <$> current (boardLayout <$> board) <*> current pairs <*> current junction) stripPressed
      dragged = attachWithMaybe (\(m, j) hand -> stepJunction m hand <$> j)
                  ((,) <$> current (editMagnet edit) <*> current junction) hands
      titled  = attachWithMaybe titleGrab (current board) pressed
      titleGrab b (Press wid ByTitle _ (w, h))
        | isNothing (boardCarry b), w > 0, h > 0 = Just wid
      titleGrab _ _ = Nothing
      titleCancel = attachWithMaybe (\b hand -> case (boardCarry b, hand) of
                                       (Just c, Cancel) | carryGrip c == ByTitle -> Just ()
                                       _                                         -> Nothing)
                      (current board) hands
  junction <- holdDyn Nothing $ leftmost
                [ Nothing <$ reset
                , Nothing <$ undone
                , Just <$> grabbed
                , fst <$> dragged
                ]
  pairsAtGrab <- holdDyn [] (tag (current pairs) titled)
  board <- foldDyn ($) (boardOf (shownCards begin)) $ leftmost
             [ const (boardOf (shownCards factory)) <$ reset
             , const . boardOf . shownCards <$> undone
             , (\ws b -> b { boardLayout = ws }) . snd <$> edited
             , (\ws b -> b { boardLayout = ws }) . snd <$> linked
             , (\ws b -> b { boardLayout = ws }) . snd <$> dragged
             , (\t b -> b { boardLayout = addCard t (boardLayout b) }) <$> added
             , (\i b -> b { boardLayout = dropCard i (boardLayout b) }) <$> dropped
             , (\(magnet, hand) -> stepBoard magnet hand)
                 <$> attach (current (editMagnet edit)) (leftmost [pressed, gate (current held) hands])
             ]
  shown <- holdUniqDyn (scene <$> editMagnet edit <*> board)
  groups <- holdDyn (shownGroups begin) $ leftmost
              [ shownGroups factory <$ reset
              , shownGroups <$> undone
              , fst <$> edited
              ]
  onBoard <- holdUniqDyn (boardLayout <$> board)
  lone    <- holdUniqDyn ((<= 1) . length <$> onBoard)
  pairs <- foldDyn ($) (shownPairs begin) $ mergeWith (.)
             [ keepPaired <$> updated onBoard
             , leftmost [ const [] <$ reset
                        , const . shownPairs <$> undone
                        , const . fst <$> linked
                        , unpairCard <$> titled
                        , const <$> tag (current pairsAtGrab) titleCancel
                        ]
             ]
  let saved = Shown <$> controls <*> groups <*> (boardLayout <$> board) <*> columns <*> pairs
  performEvent_ (liftJSM . writeSaved l <$> leftmost
    [ tag (current saved) (editFinish edit)
    , gate (current outside) (updated saved)
    ])
  pure LayerState
    { layerAtFactory  = atFactory l <$> saved
    , layerMoved      = (\e s -> not (sameShown e s)) <$> entry <*> saved
    , layerCounts     = (\s -> (length (shownGroups s), length (shownPairs s))) <$> saved
    , layerShortcut   = toggled
    , layerCards      = onBoard
    , layerShown      = saved
    }
  where
    -- Mientras se lleva un separador, las tarjetas siguen a la junta sin deslizarse.
    layerClass a dragging
      | not a     = "canvas__layer canvas__layer--hidden"
      | dragging  = "canvas__layer canvas__layer--junction"
      | otherwise = "canvas__layer"

    -- Mientras se lleva una tarjeta, ninguna junta lleva eslabón.
    loose b
      | isJust (boardCarry b) = []
      | otherwise             = boardLayout b

    -- Coger necesita cuántos px mide el lienzo ahora; la capa mide lo mismo que él.
    measure layerEl (wid, grip, p) = liftJSM $ do
      r <- DOM.getBoundingClientRect (_element_raw layerEl)
      w <- DOM.getWidth r
      h <- DOM.getHeight r
      pure (Press wid grip p (w, h))

    measureStrip layerEl (p, at) = liftJSM $ do
      r <- DOM.getBoundingClientRect (_element_raw layerEl)
      w <- DOM.getWidth r
      h <- DOM.getHeight r
      pure (p, at, (w, h))

-- | Lo que una capa le dice a la cabecera.
data LayerState t = LayerState
  { layerAtFactory  :: Dynamic t Bool
    -- ^ Si lo que enseña es el de fábrica ('Common.Saved.atFactory').
  , layerMoved      :: Dynamic t Bool
    -- ^ Si cambió desde que se entró en la edición ('Common.Saved.sameShown').
  , layerCounts     :: Dynamic t (Int, Int)
    -- ^ Cuántos grupos y cuántos emparejados tiene.
  , layerShortcut   :: Event t [Text]
    -- ^ El atajo para destacar tras cada sigla que se pulsa en sus tarjetas.
  , layerCards      :: Dynamic t [WidgetConfig]
    -- ^ Las tarjetas de su tablero.
  , layerShown      :: Dynamic t Shown
    -- ^ Lo que enseña, como se guardaría.
  }

-- | Qué claves aparecen (@Just@) y cuáles desaparecen (@Nothing@) en cada cambio del mapa; una
-- que sigue, aunque cambie su valor, no está. No dispara si ninguna aparece ni desaparece.
keyChanges :: (Reflex t, Ord k) => Dynamic t (Map k v) -> Event t (Map k (Maybe v))
keyChanges d = ffilter (not . Map.null) (attachWith changes (current d) (updated d))
  where
    changes olds news = Map.union (Nothing <$ Map.difference olds news) (Just <$> Map.difference news olds)

-- | De dónde sale un layout al abrir la página, según lo guardado en el navegador. Si
-- el navegador no deja leer, como si no hubiera nada guardado.
readSaved :: Layout -> JSM Restored
readSaved l = restoreLayout (widgets l) <$> readStored (savedKey (layoutId l))

-- | Guarda en el navegador lo que se ve de un layout. Si no deja escribir, no pasa nada.
writeSaved :: Layout -> Shown -> JSM ()
writeSaved l = writeStored (savedKey (layoutId l)) . saveLayout

-- | Dónde y por dónde aprieta el botón izquierdo sobre la tarjeta en edición, en px
-- de la ventana: por el título o por la esquina ◢. Los controles del título
-- (botones, desplegables, casillas) siguen siendo controles y no cogen la tarjeta; al
-- coger, el navegador no selecciona texto.
slotPresses :: MonadWidget t m => DOM.HTMLElement -> m (Event t (Grip, (Double, Double)))
slotPresses e = fmapMaybe id <$> wrapDomEvent e (`DOM.on` DOM.mouseDown) grab
  where
    grab = do
      which <- Mouse.getButton =<< DOM.event
      grip  <- maybe (pure Nothing) (liftJSM . gripOf) =<< DOM.target
      case grip of
        Just g | which == 0 -> do
          DOM.preventDefault
          (x, y) <- DOM.mouseClientXY
          pure (Just (g, (fromIntegral x, fromIntegral y)))
        _ -> pure Nothing
    gripOf :: DOM.HTMLElement -> JSM (Maybe Grip)
    gripOf t = do
      corner  <- DOM.closest t (".canvas--editing .widget-slot__grip" :: Text)
      title   <- DOM.closest t (".canvas--editing .widget__head" :: Text)
      control <- DOM.closest t ("button, select, input, label, a, textarea" :: Text)
      pure $ case () of
        _ | isJust corner                     -> Just ByCorner
          | isJust title && isNothing control -> Just ByTitle
          | otherwise                         -> Nothing

-- | El ratón y el teclado de toda la ventana, para quien lleva una tarjeta o un separador: el
-- puntero llega aunque salga del lienzo, y soltar fuera de la ventana también avisa.
-- Mientras se lleva algo (@carrying@), Alt no le pasa el foco al menú del navegador y
-- Esc cancela.
windowHands :: MonadWidget t m => IORef Bool -> m (Event t Hand)
windowHands carrying = do
  win   <- liftJSM DOM.currentWindowUnchecked
  moves <- wrapDomEvent win (`DOM.on` DOM.mouseMove) $ do
    (x, y) <- DOM.mouseClientXY
    alt    <- Mouse.getAltKey =<< DOM.event
    pure (Point (fromIntegral x, fromIntegral y) alt)
  ups   <- wrapDomEvent win (`DOM.on` DOM.mouseUp) (pure Release)
  downs <- wrapDomEvent win (`DOM.on` DOM.keyDown) (keyHand True)
  lifts <- wrapDomEvent win (`DOM.on` DOM.keyUp) (keyHand False)
  pure (leftmost [moves, ups, fmapMaybe id downs, fmapMaybe id lifts])
  where
    keyHand down = do
      k    <- Key.getKey =<< DOM.event
      held <- liftIO (readIORef carrying)
      case (k :: Text) of
        "Alt" | held            -> Just (AltKey down) <$ DOM.preventDefault
        "Escape" | held && down -> pure (Just Cancel)
        _                       -> pure Nothing

-- | El contorno de donde caerá la tarjeta que se lleva; escondido si no se lleva
-- ninguna o si donde está no se deja.
targetOutline :: MonadWidget t m => Dynamic t Scene -> m ()
targetOutline shown =
  elDynAttr "div" (attrs . sceneTarget <$> shown) $ divClass "canvas__target-box" blank
  where
    attrs (Just r) = "class" =: "canvas__target" <> "style" =: slotStyle r
    attrs Nothing  = "class" =: "canvas__target" <> "hidden" =: ""

-- | El contorno común de cada bloque de tarjetas emparejadas ('pairBlocks'), dentro y
-- fuera de la edición.
pairOutlines :: MonadWidget t m => Dynamic t [WidgetConfig] -> Dynamic t [CardPair] -> m ()
pairOutlines cards pairs = do
  _ <- simpleList (pairBlocks <$> cards <*> pairs) $ \r ->
         elDynAttr "div" ((\b -> "class" =: "canvas__pair" <> "style" =: blockStyle b) <$> r) blank
  pure ()

-- | El separador con asa de cada emparejado que se toca ('junctionStrips'), a lo largo del
-- tramo que comparten; la hoja solo lo enseña en edición. El de @heldNow@ lleva otra clase.
-- Devuelve el emparejado y dónde aprieta el botón izquierdo, en px de la ventana; al
-- coger, el navegador no selecciona texto.
pairStrips :: MonadWidget t m
           => Dynamic t (Maybe CardPair) -> Dynamic t [WidgetConfig] -> Dynamic t [CardPair]
           -> m (Event t (CardPair, (Double, Double)))
pairStrips heldNow cards pairs = do
  downs <- listWithKey (strips <$> cards <*> pairs) $ \_ d -> do
    (e, _) <- elDynAttr' "div" (attrs <$> heldNow <*> d) blank
    let raw = DOM.uncheckedCastTo DOM.HTMLElement (_element_raw e)
    grabs <- fmapMaybe id <$> wrapDomEvent raw (`DOM.on` DOM.mouseDown) grab
    pure (attachWith (\(p, _, _) at -> (p, at)) (current d) grabs)
  pure (switchDyn (leftmost . Map.elems <$> downs))
  where
    strips ws ps = Map.fromList [ (key p, s) | s@(p, _, _) <- junctionStrips ws ps ]
    key (CardPair a b) = (min a b, max a b)
    attrs h (p, j, at) = Map.fromList
      [ ("class", "canvas__strip " <> axis j <> (if h == Just p then " canvas__strip--held" else ""))
      , ("style", stripStyle j at)
      ]
    axis Beside = "canvas__strip--beside"
    axis Above  = "canvas__strip--above"
    grab = do
      which <- Mouse.getButton =<< DOM.event
      if which /= 0
        then pure Nothing
        else do
          DOM.preventDefault
          (x, y) <- DOM.mouseClientXY
          pure (Just (fromIntegral x, fromIntegral y))

-- | El eslabón de cada junta de dos tarjetas que se tocan ('junctionSpots'), centrado en
-- ella; la hoja solo lo enseña en edición. Lleva otra clase si las dos están emparejadas,
-- y su título dice qué hace el clic. Devuelve el emparejado de cada clic.
pairLinks :: MonadWidget t m => Dynamic t [WidgetConfig] -> Dynamic t [CardPair] -> m (Event t CardPair)
pairLinks cards pairs = do
  clicks <- listWithKey (spots <$> cards <*> pairs) $ \_ d -> do
    (e, _) <- elDynAttr' "button" (attrs <$> d) linkIcon
    pure (tag (current ((\(p, _, _, _) -> p) <$> d)) (domEvent Click e))
  pure (switchDyn (leftmost . Map.elems <$> clicks))
  where
    spots ws ps = Map.fromList
      [ (key p, (p, at, p `elem` ps, names ws p)) | (p, _, at) <- junctionSpots ws ]
    key (CardPair a b) = (min a b, max a b)
    names ws (CardPair a b) = (label ws a, label ws b)
    label ws i = maybe "" (widgetTypeLabel . widgetType) (find ((== i) . widgetId) ws)
    attrs (_, at, paired, (a, b)) = Map.fromList
      [ ("type", "button")
      , ("class", if paired then "canvas__link canvas__link--paired" else "canvas__link")
      , ("style", spotStyle at)
      , ("aria-pressed", if paired then "true" else "false")
      , ("title", if paired then "Separar " <> a <> " de " <> b else "Emparejar " <> a <> " con " <> b)
      ]
    linkIcon = svgEl "svg" (Map.fromList [ ("viewBox", "0 0 24 24"), ("width", "14"), ("height", "14")
                                         , ("fill", "none"), ("stroke", "currentColor"), ("stroke-width", "2")
                                         , ("stroke-linecap", "round"), ("stroke-linejoin", "round") ]) $ do
      svgEl "path" ("d" =: "M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71") blank
      svgEl "path" ("d" =: "M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71") blank

-- | El tirador «⠿ Mover las dos» de cada emparejado que se toca ('pairHandles'), colgado
-- del borde superior de las dos; la hoja solo lo enseña en edición. Devuelve, por cada vez
-- que se aprieta el botón izquierdo sobre él, la primera del emparejado, el agarre por el
-- bloque con la otra ('ByBlock') y dónde, en px de la ventana; al coger, el navegador no
-- selecciona texto.
pairHandleButtons :: MonadWidget t m
                  => Dynamic t [WidgetConfig] -> Dynamic t [CardPair]
                  -> m (Event t (WidgetId, Grip, (Double, Double)))
pairHandleButtons cards pairs = do
  downs <- listWithKey (handles <$> cards <*> pairs) $ \_ d -> do
    (e, _) <- elDynAttr' "button" (attrs <$> d) (text "⠿ Mover las dos")
    let raw = DOM.uncheckedCastTo DOM.HTMLElement (_element_raw e)
    grabs <- fmapMaybe id <$> wrapDomEvent raw (`DOM.on` DOM.mouseDown) grab
    pure (attachWith (\(CardPair a b, _) at -> (a, ByBlock b, at)) (current d) grabs)
  pure (switchDyn (leftmost . Map.elems <$> downs))
  where
    handles ws ps = Map.fromList [ (key p, h) | h@(p, _) <- pairHandles ws ps ]
    key (CardPair a b) = (min a b, max a b)
    attrs (CardPair (WidgetId a) (WidgetId b), at) = Map.fromList
      [ ("type", "button")
      , ("class", "pair-handle")
      , ("style", spotStyle at)
      , ("data-card", a)
      , ("data-mate", b)
      , ("title", "Arrastra: mueve el bloque entero")
      , ("aria-label", "Arrastra: mueve el bloque entero")
      ]
    grab = do
      which <- Mouse.getButton =<< DOM.event
      if which /= 0
        then pure Nothing
        else do
          DOM.preventDefault
          (x, y) <- DOM.mouseClientXY
          pure (Just (fromIntegral x, fromIntegral y))

-- | Envuelve un widget en su __slot__: el rectángulo que le da sitio en el
-- lienzo, con el estilo que calcula 'slotStyle', y con la esquina ◢ que solo se ve
-- en edición. Devuelve dónde y por dónde se coge ('slotPresses') y cada lado nuevo
-- de su tabla de mando, con su id.
--
-- __El rectángulo lo pone quien envuelve y no el widget__, y no es una elección
-- de estilo: 'renderWidget' despacha por 'widgetType' y cada widget emite su
-- propia @divClass "widget …"@ sin saber dónde va. Meterle la posición obligaría
-- a pasarle la 'WidgetConfig' a los siete y a que los siete la usaran igual.
--
-- Del estilo, aquí solo viaja lo que __depende del dato__; @position: absolute@ y
-- la separación entre widgets viven en la regla de @.widget-slot@.
--
-- __El modificador de la esquina lo pone el slot y no el widget__, por la misma
-- razón: quien sabe dónde está la tarjeta es quien la coloca. Marca a la tarjeta
-- que ocupa la esquina donde vive el botón de plegar, que es @fixed@ contra la
-- ventana (2026-09-07 b); a quién le toca lo dice 'touchesTopRight'.
--
-- Devuelve también cada cambio de grupos que se pide desde su fila, con su id, el atajo
-- tras cada sigla que se pulsa en ella ('Common.Highlight.toggleShortcut', con los grupos de
-- esta tarjeta), su id cada vez que se pulsa su ✕ y cada cambio de sus columnas, con su id.
-- Mientras @lone@ diga que es la única del tablero, su ✕ va deshabilitada.
slot :: MonadWidget t m
     => Dynamic t Blend -> Dynamic t (Maybe SessionKey) -> LiveView t -> (Dynamic t (Maybe SessionKey), LiveView t)
     -> Event t () -> CardControl -> Event t CardControl
     -> Maybe ([Text], [Text]) -> Event t (Maybe ([Text], [Text])) -> Dynamic t Bool
     -> GroupContext t -> Dynamic t Scene -> WidgetConfig
     -> m ( Event t (WidgetId, Grip, (Double, Double)), Event t (Map WidgetId CardControl), Event t (WidgetId, GroupEdit)
          , Event t [Text], Event t WidgetId, Event t (Map WidgetId (Maybe ([Text], [Text]))) )
slot blend session live polled revealed control put cols putCols lone ctx shown wc = do
  attrs  <- holdUniqDyn (slotAttrs wc <$> shown)
  let extras = maybe (CardExtras blank (pure never) (constDyn []) (constDyn []) (constDyn (Nothing, [])) (constDyn []))
                 (\title -> cardExtras title (widgetId wc) ctx)
                 (rowTitle (widgetType wc))
  (e, (turns, edits, taps, reordered)) <- elDynAttr' "div" attrs $ do
    t <- renderWidget blend session live polled revealed control put cols putCols extras wc
    divClass "widget-slot__grip" $ text "◢"
    pure t
  let raw = DOM.uncheckedCastTo DOM.HTMLElement (_element_raw e)
  grabs  <- slotPresses raw
  closes <- closePresses raw
  pb     <- getPostBuild
  performEvent_ (liftJSM . closeDisabled raw <$> leftmost [updated lone, tag (current lone) pb])
  pure ( (\(g, p) -> (widgetId wc, g, p)) <$> grabs
       , Map.singleton (widgetId wc) <$> turns
       , (,) (widgetId wc) <$> edits
       , attachWith (\(gs, atajo) sigla -> toggleShortcut gs sigla atajo)
           ((,) <$> current (cardGrouped extras) <*> current (gcShortcut ctx)) taps
       , widgetId wc <$ closes
       , Map.singleton (widgetId wc) <$> reordered )

-- | Deshabilita la ✕ de la tarjeta ('Widgets.Card.closeButton'), o la vuelve a habilitar.
closeDisabled :: DOM.HTMLElement -> Bool -> JSM ()
closeDisabled e off = do
  b <- DOM.querySelector e (".widget__close" :: Text)
  forM_ b $ \x -> if off then DOM.setAttribute x ("disabled" :: Text) ("" :: Text)
                         else DOM.removeAttribute x ("disabled" :: Text)

-- | Los clics en la ✕ de la tarjeta ('Widgets.Card.closeButton').
closePresses :: MonadWidget t m => DOM.HTMLElement -> m (Event t ())
closePresses e = fmapMaybe id <$> wrapDomEvent e (`DOM.on` DOM.click)
  (maybe (pure Nothing) (liftJSM . onClose) =<< DOM.target)
  where
    onClose :: DOM.HTMLElement -> JSM (Maybe ())
    onClose t = (() <$) <$> DOM.closest t (".widget__close" :: Text)

-- | El modo edición: si se está editando, si el imán está encendido, cuándo se
-- restablece, se termina (y se guarda) o se cancela (y no se guarda nada), y cada tipo de
-- tarjeta que se pide meter en la capa que se ve.
data Edit t = Edit
  { editOn     :: Dynamic t Bool
  , editMagnet :: Dynamic t Bool
  , editReset  :: Event t ()
  , editFinish :: Event t ()
  , editCancel :: Event t ()
  , editAdd    :: Event t WidgetType
  }

-- | Barra de pestañas, una por layout y en su orden, con «+ Layout ▾» tras ellas y los botones
-- del modo edición a su derecha ('editToggle', 'addMenu', 'magnetToggle', y «Restablecer» y
-- «Cancelar» con 'confirmButton'). Arranca con las pestañas de @owned@ y devuelve cómo
-- cambian, con la clave @(orden, id)@ (una nueva, tras la de mayor orden), el id del layout
-- activo (arranca en el primero; 'Nothing' si no hay ninguno) y el modo edición; cambiar de
-- layout no saca de la edición.
--
-- __Crear y borrar pestañas es parte de la edición__ (2026-12-02 (x)): «+ Layout ▾» y la ✕ de
-- la pestaña activa solo se ven al editar. La nueva queda activa; tras borrar, la de su
-- izquierda (si era la primera, la nueva primera; 'Nothing' si no queda ninguna). La copia
-- sale con lo que enseña la activa (@shownNow@), escrito en su clave antes de añadirla; la de
-- una plantilla, sin nada guardado bajo su id. Una nueva nunca toma el id de una pestaña de
-- la entrada. «Terminar» guarda la lista si cambió y quita lo guardado de las que ya no están;
-- «Cancelar» vuelve a las pestañas de la entrada (y a la activa, si la de ahora no estaba) y
-- quita lo guardado de las creadas.
--
-- __Renombrar también__ (2026-12-02 (v) y (x)): ✎, junto a la ✕ de la pestaña activa y solo al
-- editar, vuelve la pestaña una caja con el nombre ('nameBox'); mientras está abierta, ✎ y ✕ se
-- esconden. Enter o salir de la caja ponen el nombre escrito, sin espacios a los lados; vacío o
-- Esc dejan el de antes. Como lo demás de la lista, se guarda al «Terminar» y «Cancelar» lo
-- devuelve.
--
-- @unfit@ dice qué layouts volvieron al de fábrica porque lo guardado no encajaba: cada uno
-- lleva un asterisco, y hay __una sola nota__ para todos, bajo el primero de ellos, abierta al cargar.
-- Pulsarla la cierra y pasar el ratón por un botón con asterisco la vuelve a
-- enseñar; asteriscos y nota se quitan al entrar en edición y vuelven si se cancela.
-- «Restablecer» pregunta si lo que se ve no es el de fábrica (@atFactoryNow@), y dice
-- cuántos grupos quita y cuántos emparejados deshace (@countsNow@); «Cancelar», si algo cambió
-- desde que se entró (@movedNow@, o la lista). «+ Widget ▾» mira las tarjetas de la capa que se
-- ve (@cardsNow@).
layoutSwitcher :: MonadWidget t m
               => [OwnLayout] -> (LayoutId -> Bool) -> Dynamic t Bool -> Dynamic t Bool
               -> Dynamic t (Int, Int) -> Dynamic t [WidgetConfig] -> Dynamic t (Maybe Shown)
               -> Event t Template
               -> m (Dynamic t (Map (Int, LayoutId) OwnLayout), Dynamic t (Maybe LayoutId), Edit t)
layoutSwitcher owned unfit atFactoryNow movedNow countsNow cardsNow shownNow fromCanvas = divClass "layout-switcher" $ mdo
  let entering = () <$ ffilter id (updated editing)
      tabs0    = Map.fromList [((n, ownId o), o) | (n, o) <- zip [0 :: Int ..] owned]
      first    = ownId <$> listToMaybe owned
  -- Antes de montar las pestañas y «+ Layout ▾»: leen de aquí, al montarse, si se edita, su
  -- nombre y si es la activa.
  editing <- holdDyn False $ leftmost [False <$ cancel, not <$> tag (current editing) toggled]
  let finish = gate (current editing) toggled
  createdIds <- foldDyn ($) [] $ leftmost [const [] <$ entering, (:) . ownId <$> created]
  renaming <- holdDyn Nothing $ leftmost
    [ Just <$> pens
    , Nothing <$ boxClosed
    , Nothing <$ updated editing
    ]
  tabs <- foldDyn ($) tabs0 $ leftmost
    [ const <$> tag (current entryTabs) cancel
    , (\o ts -> Map.insert (nextOrder ts, ownId o) o ts) <$> created
    , (\i -> Map.filter ((/= i) . ownId)) <$> deletes
    , (\(i, n) ts -> Map.fromList (zip (Map.keys ts) (renameOwn i n (Map.elems ts)))) <$> renamed
    ]
  active <- holdDyn first $ leftmost
    [ Just <$> clicks
    , Just . ownId <$> created
    , attachWith (flip leftOf) (current ordered) deletes
    , attachWith (\(a, ea, es) () -> if any ((== a) . Just . ownId) es then a else ea)
        ((,,) <$> current active <*> current activeAtEntry <*> current (Map.elems <$> entryTabs)) cancel
    ]
  entryTabs     <- holdDyn tabs0 (tag (current tabs) entering)
  activeAtEntry <- holdDyn first (tag (current active) entering)
  notedAtEntry <- holdDyn True (tag (current noted) entering)
  noted <- holdDyn True $ leftmost [False <$ entering, tag (current notedAtEntry) cancel]
  open  <- holdDyn True (False <$ fromItems tabCloses items)
  hover <- holdDyn False (fromItems tabHovers items)
  let shown     = (&&) <$> noted <*> ((||) <$> open <*> hover)
      ordered   = Map.elems <$> tabs
      names     = map ownName . filter (unfit . ownId) <$> ordered
      holder    = listToMaybe . filter unfit . map ownId <$> ordered
      clicks    = fromItems tabClicks items
      deletes   = fromItems tabDeletes items
      pens      = fromItems tabPens items
      boxClosed = fromItems tabRenames items
      -- Lo que dice la caja abierta: «Terminar» lo pone aunque la caja aún no se haya cerrado.
      typedNow  = join (foldr (\e r -> (<|>) <$> tabTyped e <*> r) (constDyn Nothing) . Map.elems <$> items)
      pending   = (>>= \(i, t) -> validName (i, Just t)) <$> typedNow
      renamed   = leftmost [fmapMaybe validName boxClosed, fmapMaybe id (tag (current pending) finish)]
  items <- listHoldWithKey tabs0 (keyChanges tabs) $ \k@(_, i) o -> do
    holds  <- sample (current ((== Just i) <$> holder))
    note   <- sample (current (unfitNote <$> names))
    typing <- holdUniqDyn ((== Just i) <$> renaming)
    let name  = ownName . fromMaybe o . Map.lookup k <$> tabs
        tools = (\e a t -> e && a == Just i && not t) <$> editing <*> active <*> typing
    (c, h, x) <- layoutButton typing noted shown (unfit i) holds note name
    boxes <- widgetHold (pure (never, constDyn Nothing)) (nameBox name <$> updated typing)
    (p, _) <- elDynAttr' "button" (penAttrs <$> tools) $ text "✎"
    d <- confirmButton (deleteConfirm name) tools (constDyn True)
    pure TabEvents
      { tabClicks  = i <$ c
      , tabHovers  = h
      , tabCloses  = x
      , tabDeletes = i <$ d
      , tabPens    = i <$ domEvent Click p
      , tabRenames = (,) i <$> gate (current typing) (switchDyn (fst <$> boxes))
      , tabTyped   = fmap ((,) i) <$> (snd =<< boxes)
      }
  (copyAsked, templateAsked) <- layoutAdd editing (fmap ownName <$> activeTab)
  let used      = (\ts es -> map snd (Map.keys ts ++ Map.keys es)) <$> tabs <*> entryTabs
      activeTab = (\a os -> a >>= \i -> find ((== i) . ownId) os) <$> active <*> ordered
      listMoved = (/=) <$> ordered <*> (Map.elems <$> entryTabs)
      copyWanted = attachWithMaybe (\(us, a, s) () -> (\o sh -> (fst (addCopy us o []), sh)) <$> a <*> s)
                     ((,,) <$> current used <*> current activeTab <*> current shownNow) copyAsked
      templateWanted = attachWith (\us t -> fst (addFromTemplate us t [])) (current used) (leftmost [templateAsked, fromCanvas])
  copied <- performEvent ((\(n, s) -> n <$ liftJSM (writeStored (savedKey (ownId n)) (saveLayout s))) <$> copyWanted)
  fresh  <- performEvent ((\n -> n <$ liftJSM (removeStored (savedKey (ownId n)))) <$> templateWanted)
  let created = leftmost [copied, fresh]
  performEvent_ $ liftJSM . writeStored layoutsKey . saveOwnLayouts . (\(ts, n) -> Map.elems ts ++ [n])
    <$> gate (not <$> current editing) (attach (current tabs) created)
  let kept = pendingIn <$> current pending <*> current ordered
  performEvent_ (liftJSM . finishList <$> tag ((,,) <$> kept <*> current entryTabs <*> current createdIds) finish)
  performEvent_ (liftJSM . mapM_ (removeStored . savedKey) <$> tag (current createdIds) cancel)
  toggled <- editToggle editing
  add    <- addMenu ((&&) <$> editing <*> (isJust <$> active)) cardsNow
  magnet <- magnetToggle editing cancel
  reset  <- confirmButton resetConfirm editing (not <$> atFactoryNow)
  cancel <- confirmButton cancelConfirm editing ((||) <$> movedNow <*> listMoved)
  pure (tabs, active, Edit editing magnet reset finish cancel add)
  where
    resetConfirm  = Confirm "reset" "reset-button" "↺ Restablecer" (uncurry resetQuestion <$> countsNow)
    cancelConfirm = Confirm "cancel" "cancel-button" "✗ Cancelar" (constDyn "¿Descartar los cambios?")
    deleteConfirm name = Confirm "layout-delete" "layout-delete" "✕" ((\n -> "¿Borrar «" <> n <> "»?") <$> name)
    penAttrs on =
      "type" =: "button" <> "class" =: "switcher__btn layout-rename" <> "title" =: "Renombrar"
        <> (if on then mempty else "hidden" =: "")
    nextOrder ts = maybe 0 ((+ 1) . fst . fst) (Map.lookupMax ts)
    leftOf i os = case takeWhile ((/= i) . ownId) os of
      []     -> ownId <$> listToMaybe (deleteOwn i os)
      before -> Just (ownId (last before))
    pendingIn p os = maybe os (\(i, n) -> renameOwn i n os) p
    finishList (kept, es, cs) = do
      when (kept /= Map.elems es) $ writeStored layoutsKey (saveOwnLayouts kept)
      mapM_ (removeStored . savedKey) [i | i <- map ownId (Map.elems es) ++ cs, i `notElem` map ownId kept]

-- | Lo que sale de la pestaña de un layout: su clic, el ratón sobre el asterisco, el clic en la
-- nota, «Sí» a su ✕, su ✎, cómo se cerró su caja del nombre ('nameBox') y lo que dice mientras
-- está abierta.
data TabEvents t = TabEvents
  { tabClicks  :: Event t LayoutId
  , tabHovers  :: Event t Bool
  , tabCloses  :: Event t ()
  , tabDeletes :: Event t LayoutId
  , tabPens    :: Event t LayoutId
  , tabRenames :: Event t (LayoutId, Maybe Text)
  , tabTyped   :: Dynamic t (Maybe (LayoutId, Text))
  }

-- | Lo que da cualquiera de las pestañas montadas.
fromItems :: Reflex t => (v -> Event t a) -> Dynamic t (Map k v) -> Event t a
fromItems f items = switchDyn (leftmost . map f . Map.elems <$> items)

-- | La caja del nombre de la pestaña (con 'True'; con 'False', nada): arranca con @name@, enfocada
-- y con el texto seleccionado, y con la pista de las teclas a su derecha. Devuelve el texto al
-- pulsar Enter o salir de ella, y 'Nothing' con Esc, que no llega a la página; y lo que dice la
-- caja mientras está montada.
nameBox :: MonadWidget t m => Dynamic t Text -> Bool -> m (Event t (Maybe Text), Dynamic t (Maybe Text))
nameBox _ False = pure (never, constDyn Nothing)
nameBox name True = do
  shown <- sample (current name)
  box <- inputElement $ def
    & inputElementConfig_initialValue .~ shown
    & inputElementConfig_elementConfig . elementConfig_initialAttributes
        .~ ("class" =: "layout-switcher__name" <> "aria-label" =: "Nombre del layout"
              <> "size" =: T.pack (show (max 12 (T.length shown + 2))))
  elClass "span" "layout-switcher__hint" $ text "Enter guarda · Esc deja el nombre"
  let raw = _inputElement_raw box
  mounted <- delay 0 =<< getPostBuild
  performEvent_ (liftJSM (focusWhenMounted raw) <$ mounted)
  keys <- wrapDomEvent raw (`DOM.on` DOM.keyDown) $ do
    k <- Key.getKey =<< DOM.event
    when (k == ("Escape" :: Text)) DOM.stopPropagation
    v <- Input.getValue raw
    pure (k, v)
  leaves <- wrapDomEvent raw (`DOM.on` DOM.blur) (Input.getValue raw)
  let closed = leftmost
        [ Just . snd <$> ffilter ((== "Enter") . fst) keys
        , Nothing <$ ffilter ((== "Escape") . fst) keys
        , Just <$> leaves
        ]
  pure (closed, Just <$> _inputElement_value box)

-- | El nombre nuevo de una pestaña, sin espacios a los lados; 'Nothing' si es Esc o queda vacío.
validName :: (LayoutId, Maybe Text) -> Maybe (LayoutId, Text)
validName (i, t) = (,) i <$> (mfilter (not . T.null) . fmap T.strip) t

-- | El botón de un layout: con asterisco mientras @noted@ si su guardado no encajó
-- (@unfit@), y con la nota debajo si es quien la lleva (@holds@), enseñada mientras
-- @shown@. Devuelve el clic, si el ratón entra o sale del botón con asterisco, y el
-- clic en la nota. Mientras @hidden@, no se ve.
layoutButton :: MonadWidget t m
             => Dynamic t Bool -> Dynamic t Bool -> Dynamic t Bool -> Bool -> Bool -> T.Text
             -> Dynamic t T.Text
             -> m (Event t (), Event t Bool, Event t ())
layoutButton hidden noted shown unfit holds note label = elDynAttr "span" (itemAttrs <$> hidden) $ do
  let marked = (&& unfit) <$> noted
  (b, _) <- elDynClass' "button" (buttonClass <$> marked) $ dynText (buttonLabel <$> marked <*> label)
  closes <- if holds
    then do
      (n, _) <- elDynClass' "div" (noteClass <$> shown) $ text note
      pure (domEvent Click n)
    else pure never
  let hovers = gate (current marked) $
        leftmost [True <$ domEvent Mouseenter b, False <$ domEvent Mouseleave b]
  pure (domEvent Click b, hovers, closes)
  where
    buttonClass m
      | m         = "switcher__btn switcher__btn--noted"
      | otherwise = "switcher__btn"
    buttonLabel m l
      | m         = l <> "*"
      | otherwise = l
    itemAttrs h = "class" =: "layout-switcher__item" <> (if h then "hidden" =: "" else mempty)
    noteClass s
      | s         = "layout-note layout-note--open"
      | otherwise = "layout-note"

-- | Un botón de la edición que pregunta antes de actuar: su clase (@reset@ da
-- @confirm--reset@), la del botón, su texto y su pregunta.
data Confirm t = Confirm
  { confirmKind     :: Text
  , confirmClass    :: Text
  , confirmLabel    :: Text
  , confirmQuestion :: Dynamic t Text
  }

-- | Un botón solo visible en edición. Si @risky@ no lo es, actúa sin más; si lo es,
-- en su sitio pregunta «… Sí · No», y solo «Sí» actúa. Cualquier clic fuera de la
-- pregunta, y salir de la edición, cuentan como «No».
confirmButton :: MonadWidget t m => Confirm t -> Dynamic t Bool -> Dynamic t Bool -> m (Event t ())
confirmButton c editing risky = mdo
  (pressed, yes, no) <- elClass "span" ("confirm confirm--" <> confirmKind c) $ do
    (b, _) <- elDynAttr' "button" (buttonAttrs <$> editing <*> asking) $ text (confirmLabel c)
    (y, n) <- elDynAttr "span" (questionAttrs <$> editing <*> asking) $ do
      dynText (confirmQuestion c)
      (y, _) <- elClass' "button" "switcher__btn confirm__yes" $ text "Sí"
      (n, _) <- elClass' "button" "switcher__btn" $ text "No"
      pure (domEvent Click y, domEvent Click n)
    pure (domEvent Click b, y, n)
  outside <- clicksOutside (".confirm--" <> confirmKind c)
  asking <- holdDyn False $ leftmost
    [ True <$ gate (current risky) pressed
    , False <$ leftmost [yes, no, outside, () <$ ffilter not (updated editing)]
    ]
  pure (leftmost [gate (not <$> current risky) pressed, yes])
  where
    buttonAttrs shown a =
      "class" =: ("switcher__btn " <> confirmClass c)
        <> (if shown && not a then mempty else "hidden" =: "")
    questionAttrs shown a =
      "class" =: "confirm__question"
        <> (if shown && a then mempty else "hidden" =: "")

-- | Los clics de la ventana que caen fuera de lo que casa con @selector@.
clicksOutside :: MonadWidget t m => Text -> m (Event t ())
clicksOutside selector = do
  win <- liftJSM DOM.currentWindowUnchecked
  fmapMaybe id <$> wrapDomEvent win (`DOM.on` DOM.click)
    (maybe (pure (Just ())) (liftJSM . away) =<< DOM.target)
  where
    away :: DOM.HTMLElement -> JSM (Maybe ())
    away t = (\hit -> if isJust hit then Nothing else Just ()) <$> DOM.closest t selector

-- | «+ Widget ▾», solo visible en edición: abre la lista de 'catalog', cada uno con su
-- título ('widgetTypeLabel'). El que no tiene hueco en @cards@ ('firstHole') va en gris con
-- «no cabe: no hay hueco» y no se pulsa. Devuelve el tipo que se pulsa; pulsar uno, un clic
-- fuera o salir de la edición cierran la lista.
addMenu :: MonadWidget t m => Dynamic t Bool -> Dynamic t [WidgetConfig] -> m (Event t WidgetType)
addMenu editing cards = elClass "span" "widget-add" $ mdo
  (b, _) <- elDynAttr' "button" (buttonAttrs <$> editing <*> open) $ text "+ Widget ▾"
  picked <- elDynAttr "div" (listAttrs <$> open) $ leftmost <$> mapM item catalog
  outside <- clicksOutside ".widget-add"
  open <- holdDyn False $ leftmost
    [ not <$> tag (current open) (domEvent Click b)
    , False <$ leftmost [() <$ picked, outside, () <$ ffilter not (updated editing)]
    ]
  pure picked
  where
    item t = do
      let fits = (\ws -> isJust (firstHole ws t)) <$> cards
      (e, _) <- elDynAttr' "button" (itemAttrs <$> fits) $ do
        elClass "span" "widget-add__name" $ text (widgetTypeLabel t)
        elDynAttr "span" (noteAttrs <$> fits) $ text "no cabe: no hay hueco"
      pure (t <$ gate (current fits) (domEvent Click e))
    buttonAttrs shown o =
      "class" =: (if o then "switcher__btn widget-add__btn widget-add__btn--open" else "switcher__btn widget-add__btn")
        <> "type" =: "button"
        <> (if shown then mempty else "hidden" =: "")
    listAttrs o = "class" =: "widget-add__list" <> (if o then mempty else "hidden" =: "")
    itemAttrs f =
      "type" =: "button"
        <> (if f then "class" =: "widget-add__item" else "class" =: "widget-add__item widget-add__item--unfit" <> "disabled" =: "")
    noteAttrs f = "class" =: "widget-add__note" <> (if f then "hidden" =: "" else mempty)

-- | El bloque del lienzo sin layouts (visible mientras @empty@): una plantilla por botón, con su
-- nombre y el texto de sus tarjetas ('templateCards'). Devuelve la plantilla pulsada.
emptyCanvas :: MonadWidget t m => Dynamic t Bool -> m (Event t Template)
emptyCanvas empty = elDynAttr "div" (attrs <$> empty) $ do
  el "h2" $ text "No tienes ningún layout"
  el "p" $ text "Empieza desde una plantilla. La copia es tuya: muévela, renómbrala o bórrala; la plantilla no cambia."
  leftmost <$> divClass "canvas-empty__templates" (mapM item templates)
  where
    attrs e = "class" =: "canvas-empty" <> (if e then mempty else "hidden" =: "")
    item t = do
      (b, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "canvas-empty__template") $ do
        elClass "span" "canvas-empty__name" $ text (templateName t)
        elClass "span" "canvas-empty__cards" $ text (templateCards (templateLayout t))
      pure (t <$ domEvent Click b)

-- | «+ Layout ▾», solo visible en edición: abre la lista con la copia de la pestaña activa
-- (@activeName@; sin activa, no está), el rótulo «Desde una plantilla», que no se pulsa, y una
-- entrada por plantilla de 'Common.OwnLayouts.templates'. Devuelve la copia y la plantilla que se
-- pulsan; pulsar una, un clic fuera o salir de la edición cierran la lista.
layoutAdd :: MonadWidget t m => Dynamic t Bool -> Dynamic t (Maybe Text) -> m (Event t (), Event t Template)
layoutAdd editing activeName = elClass "span" "layout-add" $ mdo
  (b, _) <- elDynAttr' "button" (buttonAttrs <$> editing <*> open) $ text "+ Layout ▾"
  (copy, picked) <- elDynAttr "div" (listAttrs <$> open) $ do
    (c, _) <- elDynAttr' "button" (copyAttrs <$> activeName) $ dynText (maybe "" copyName <$> activeName)
    elClass "span" "layout-add__label" $ text "Desde una plantilla"
    ts <- mapM item templates
    pure (gate (current (isJust <$> activeName)) (domEvent Click c), leftmost ts)
  outside <- clicksOutside ".layout-add"
  open <- holdDyn False $ leftmost
    [ not <$> tag (current open) (domEvent Click b)
    , False <$ leftmost [copy, () <$ picked, outside, () <$ ffilter not (updated editing)]
    ]
  pure (copy, picked)
  where
    item t = do
      (e, _) <- elAttr' "button" ("type" =: "button" <> "class" =: "layout-add__item") $ text (templateName t)
      pure (t <$ domEvent Click e)
    buttonAttrs shown o =
      "class" =: (if o then "switcher__btn layout-add__btn layout-add__btn--open" else "switcher__btn layout-add__btn")
        <> "type" =: "button"
        <> (if shown then mempty else "hidden" =: "")
    listAttrs o = "class" =: "layout-add__list" <> (if o then mempty else "hidden" =: "")
    copyAttrs a =
      "type" =: "button" <> "class" =: "layout-add__item layout-add__copy"
        <> (if isJust a then mempty else "hidden" =: "")

-- | El interruptor del imán, solo visible en edición. Arranca encendido y recuerda
-- cómo se dejó hasta recargar; @cancel@ lo devuelve a como estaba al entrar en la
-- edición. Encendido queda marcado y lleva ✓.
magnetToggle :: MonadWidget t m => Dynamic t Bool -> Event t () -> m (Dynamic t Bool)
magnetToggle editing cancel = mdo
  (e, _) <- elDynAttr' "button" (attrs <$> editing <*> magnet) $ dynText (label <$> magnet)
  atEntry <- holdDyn True (tag (current magnet) (ffilter id (updated editing)))
  magnet  <- holdDyn True $ leftmost
    [ tag (current atEntry) cancel
    , not <$> tag (current magnet) (domEvent Click e)
    ]
  pure magnet
  where
    attrs shown o =
      "class" =: (if o then "switcher__btn magnet-toggle magnet-toggle--on"
                       else "switcher__btn magnet-toggle")
        <> (if shown then mempty else "hidden" =: "")
    label o
      | o         = "⊞ Imán ✓"
      | otherwise = "⊞ Imán"

-- | El botón del modo edición (2026-09-29 (g)): entra y sale según @editing@, que lo
-- sostiene quien llama y arranca fuera. Nombra a dónde lleva, como el aspecto de la banda; en
-- edición queda marcado. Devuelve sus clics.
editToggle :: MonadWidget t m => Dynamic t Bool -> m (Event t ())
editToggle editing = do
  (e, _) <- elDynClass' "button" (toggleClass <$> editing) $
              dynText (toggleLabel <$> editing)
  pure (domEvent Click e)
  where
    toggleClass on
      | on        = "switcher__btn edit-toggle edit-toggle--on"
      | otherwise = "switcher__btn edit-toggle"
    toggleLabel on
      | on        = "✓ Terminar edición"
      | otherwise = "✎ Editar layout"

-- | Despacha una 'WidgetConfig' a su widget según 'widgetType'. Total sobre los
-- __nueve__ constructores de 'WidgetType'; los aún no implementados caen en un
-- placeholder (no @error@ parcial). 'params' no se consume todavía.
--
-- 'HistoricalStats' y 'ConstructorStats' son dos ramas desde 2026-08-26, una por
-- clasificación: antes 'HistoricalStats' montaba un widget que pintaba las dos
-- tablas. La totalidad de este @case@ es la que cobra el constructor nuevo, y
-- __solo bajo GHCJS__ (@-Wall@ del paquete @frontend@).
--
-- __El refresco del directo, el aviso de que la capa se enseña, lo de Lap Comparison
-- al arrancar y lo que ponen «Restablecer» y «Cancelar» atraviesan las nueve ramas y
-- cada uno lo usa una__, por la misma razón por la que el rectángulo no lo lleva el
-- widget: quien conoce el dato es quien monta, y darlo solo a la rama que lo pide
-- exigiría que el @case@ devolviera funciones de tipos distintos. Solo Lap Comparison
-- devuelve sus cambios; las demás, 'never'. Live Timing, Pilotos y Tyre Strategy devuelven
-- además la sigla de cada pulsación para el atajo (2026-11-24 (l)); las demás, 'never'. Las
-- columnas van igual: solo las usan Live Timing, Pilotos y Constructores, que devuelven sus
-- cambios; las demás, 'never'.
--
-- @extras@ es lo que los grupos le ponen a la tarjeta ('Widgets.Groups.cardExtras'): los
-- puntos, la fila bajo la cabecera y lo que destaca; lo que pide la fila se devuelve junto a
-- lo demás. Constructores no lo monta.
--
-- «Control de carrera», «Tiempo» y «Radio» no reciben @session@ ni @live@ sino el par que les da la
-- página: la sesión de 'Common.Session.fetchedSession' y lo que se ve con ella.
renderWidget :: MonadWidget t m
             => Dynamic t Blend -> Dynamic t (Maybe SessionKey) -> LiveView t -> (Dynamic t (Maybe SessionKey), LiveView t)
             -> Event t () -> CardControl -> Event t CardControl
             -> Maybe ([Text], [Text]) -> Event t (Maybe ([Text], [Text]))
             -> CardExtras t m (Event t GroupEdit) -> WidgetConfig
             -> m (Event t CardControl, Event t GroupEdit, Event t Text, Event t (Maybe ([Text], [Text])))
renderWidget blend session live (fetched, fetchedLive) revealed control put cols putCols extras wc = case widgetType wc of
  LiveTiming       -> (\(g, taps, r) -> (never, g, taps, r)) <$> liveTimingWidget session live extras cols putCols
  LapComparison    -> (\(c, g) -> (c, g, never, never)) <$> comparisonWidget blend session live revealed control put extras
  TyreStrategy     -> tapped <$> tyreStrategyWidget session live extras
  HistoricalStats  -> (\(g, taps, r) -> (never, g, taps, r)) <$> driverStatsWidget session extras cols putCols
  ConstructorStats -> (\r -> (never, never, never, r)) <$> constructorStatsWidget session cols putCols
  RaceControlLog   -> (\g -> (never, g, never, never)) <$> raceControlWidget fetched fetchedLive extras
  TrackWeather     -> (never, never, never, never) <$ weatherWidget fetched fetchedLive
  TeamRadioLog     -> (\g -> (never, g, never, never)) <$> radioWidget fetched fetchedLive extras
  Custom           -> (never, never, never, never) <$ placeholderWidget "Custom"
  where
    tapped (g, taps) = (never, g, taps, never)

-- | Widget aún no disponible: recuadro con etiqueta del tipo.
placeholderWidget :: DomBuilder t m => T.Text -> m ()
placeholderWidget name = divClass "widget widget--placeholder" $ do
  divClass "widget__head" $ el "h2" $ text name
  elClass "p" "status status--placeholder" $ text "Widget no disponible"
