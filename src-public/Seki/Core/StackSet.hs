{- | The workspace, screen, and window zipper behind seki's tiling state,
ported from xmonad 0.18.1's @XMonad.StackSet@ with its semantics.

Windows and screens are river identities, and screens carry no geometry. The
runtime builds every 'StackSet', 'Screen', and 'Workspace', so this module
offers no constructors or record updaters for them; inspect them through their
observer functions and transform a 'StackSet' through the exported operations.
-}
module Seki.Core.StackSet (
  -- * Types
  StackSet,
  current,
  visible,
  hidden,
  Screen,
  workspace,
  output,
  Workspace,
  tag,
  layout,
  stack,
  Stack (..),
  WindowId,
  OutputId,

  -- * Observation
  peek,
  index,
  integrate,
  integrate',
  differentiate,
  currentTag,
  member,
  findTag,
  lookupWorkspace,
  screens,
  workspaces,
  allWindows,

  -- * Focus
  focusUp,
  focusDown,
  focusMaster,
  focusWindow,

  -- * Ordering
  swapUp,
  swapDown,
  swapMaster,
  shiftMaster,

  -- * Membership
  insertUp,
  delete,
  filter,
  shift,
  shiftWin,

  -- * Workspaces
  view,
  greedyView,
  mapLayout,
) where

import Seki.Internal.Core.StackSet (
  OutputId,
  Screen,
  Stack (..),
  StackSet,
  WindowId,
  Workspace,
  allWindows,
  currentTag,
  delete,
  differentiate,
  filter,
  findTag,
  focusDown,
  focusMaster,
  focusUp,
  focusWindow,
  greedyView,
  index,
  insertUp,
  integrate,
  integrate',
  lookupWorkspace,
  mapLayout,
  member,
  peek,
  screens,
  shift,
  shiftMaster,
  shiftWin,
  swapDown,
  swapMaster,
  swapUp,
  view,
  workspaces,
 )
import Seki.Internal.Core.StackSet qualified as Internal
import Prelude (Maybe)

-- | The focused output and the workspace it shows.
current :: StackSet i l -> Screen i l
current = Internal.current

-- | The other outputs and the workspaces they show.
visible :: StackSet i l -> [Screen i l]
visible = Internal.visible

-- | The workspaces no output shows.
hidden :: StackSet i l -> [Workspace i l]
hidden = Internal.hidden

-- | The workspace shown on a screen.
workspace :: Screen i l -> Workspace i l
workspace = Internal.workspace

-- | The river output showing a screen.
output :: Screen i l -> OutputId
output = Internal.output

-- | The workspace's tag.
tag :: Workspace i l -> i
tag = Internal.tag

-- | The workspace's layout.
layout :: Workspace i l -> l
layout = Internal.layout

-- | The workspace's window stack, or 'Nothing' when empty.
stack :: Workspace i l -> Maybe (Stack WindowId)
stack = Internal.stack
