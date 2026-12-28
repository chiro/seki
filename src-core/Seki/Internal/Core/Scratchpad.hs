module Seki.Internal.Core.Scratchpad (
  togglePad,
  resetPad,
  managePad,
  closePad,
  ownedWindow,
) where

import Data.Map.Strict qualified as Map
import Data.Monoid (Endo (..))
import Data.Set qualified as Set
import Seki.Internal.Core.ManageHook (ManageHook, WindowProps, runQuery)
import Seki.Internal.Core.Scratchpad.Types
import Seki.Internal.Core.StackSet (FloatGeom (..), WindowId)
import Seki.Internal.Core.StackSet qualified as W
import Seki.Internal.Core.State

ownedWindow :: ScratchpadState -> Maybe WindowId
ownedWindow (HiddenPad w _) = Just w
ownedWindow (ShownPad w _) = Just w
ownedWindow _ = Nothing

stackSet :: CoreState i l -> W.StackSet i l
stackSet = asStackSet . coreWorkspaces

onStack :: (W.StackSet i l -> W.StackSet i l) -> CoreState i l -> CoreState i l
onStack = overWorkspaces . onStackSet

putPad :: String -> ScratchpadState -> CoreState i l -> CoreState i l
putPad name slot st = st{coreScratchpads = Map.insert name slot (coreScratchpads st)}

padGeometry :: String -> CoreState i l -> FloatGeom
padGeometry name st = maybe ClientSized snd (Map.lookup name (coreScratchpadDefinitions st))

showPad :: String -> WindowId -> FloatGeom -> CoreState i l -> CoreState i l
showPad name w geom st =
  putPad name (ShownPad w (W.peek (stackSet st))) $
    (onStack (W.float w geom . W.insertUp w . W.delete w) st){coreFullscreen = Set.delete w (coreFullscreen st)}

{- | Launch an absent pad, hide one shown on the current workspace, and show any
other there. Headless, the remembered workspace is the current one.
-}
togglePad :: (Eq i) => String -> CoreState i l -> (CoreState i l, [ScratchpadEffect])
togglePad name st = case Map.lookup name (coreScratchpadDefinitions st) of
  Nothing -> (st, [PadNotice ("unknown scratchpad: " <> name)])
  Just (command, _) -> case Map.lookup name (coreScratchpads st) of
    Nothing ->
      let generation = coreScratchpadGeneration st + 1
       in (putPad name (LaunchPending generation) st{coreScratchpadGeneration = generation}, [ReclaimPadFocus, LaunchPad name generation command])
    Just LaunchPending{} -> (st, [])
    Just (HiddenPad w geom) -> (showPad name w geom st, [ReclaimPadFocus])
    Just (ShownPad w prior)
      | onCurrent w ss -> (putPad name (HiddenPad w (box w)) (onStack (hide w prior) st){coreFullscreen = Set.delete w (coreFullscreen st)}, [ReclaimPadFocus])
      | otherwise -> (showPad name w (box w) st, [ReclaimPadFocus])
 where
  ss = stackSet st
  box w = Map.findWithDefault (padGeometry name st) w (W.floating ss)
  onCurrent w x = W.findTag w x == Just (W.currentTag x)
  -- Only a focused pad has focus to give back.
  hide w prior x = case prior of
    Just old | W.peek x == Just w, onCurrent old x -> W.focusWindow old (W.delete w x)
    _ -> W.delete w x

resetPad :: String -> CoreState i l -> (CoreState i l, [ScratchpadEffect])
resetPad name st = case Map.lookup name (coreScratchpads st) of
  Just LaunchPending{} -> reset
  _ -> (st, [])
 where
  reset = (st{coreScratchpads = Map.delete name (coreScratchpads st)}, [PadNotice ("scratchpad reset: " <> name <> "; operator is responsible for cleaning up the previous detached command; reset cannot prove it has exited")])

managePad :: [Scratchpad] -> ManageHook i l -> WindowId -> WindowProps -> CoreState i l -> (CoreState i l, [ScratchpadEffect])
managePad definitions hook w props st
  | any ((== Just w) . ownedWindow) (Map.elems (coreScratchpads st)) || inWorkspace = (st, [])
  | p : _ <- filter (\p -> runQuery (scratchpadQuery p) w props) definitions =
      let name = scratchpadName p
       in case Map.lookup name (coreScratchpads st) >>= ownedWindow of
            Nothing -> (showPad name w (FloatAt (scratchpadGeometry p)) st, [])
            Just _ ->
              let firstWarning = name `Set.notMember` coreScratchpadWarnings st
               in (ordinary{coreScratchpadWarnings = Set.insert name (coreScratchpadWarnings st)}, [PadNotice ("scratchpad ambiguous extra match for " <> name <> "; keeping ordinary window") | firstWarning])
  | otherwise = (ordinary, [])
 where
  ordinary = overWorkspaces (manageWindow (appEndo (runQuery hook w props)) w) st
  inWorkspace = W.member w (stackSet st)

closePad :: WindowId -> CoreState i l -> CoreState i l
closePad w st = (overWorkspaces (unmanageWindow w) st){coreScratchpads = Map.filter ((/= Just w) . ownedWindow) (coreScratchpads st)}
