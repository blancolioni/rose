-- What trellis's scripts are written against (ADR 0065, section 3):
-- Haskell's own types for what a script is told and what it answers, and
-- the adapters that give a script's functions the types of the
-- specification, Trellis.Host, which trellis calls.
--
--   module Layouts.Columns where
--
--   import Trellis
--   import qualified Trellis.Host as Host
--
--   columns :: Layout
--   columns env x y w h n = ...
--
--   hostColumns :: Host.Layout
--   hostColumns = layout columns
--
--   foreign export skit "columns" hostColumns :: Host.Layout
module Trellis
  ( Place, Env (..), Layout, Action (..)
  , layout, keys, status, mirror
  ) where

import qualified Trellis.Host as Host

-- A window's index in the shown workspace, from 1 at the master, and
-- its x, y, width and height: as Trellis.Host has it.
type Place = (Int, Int, Int, Int, Int)

-- What trellis tells a script. parameter looks up a parameter of the
-- shown workspace by name, giving its second argument if there is none.
-- What a call isn't told is 0, or "" for the layout's name.
data Env = Env
  { parameter     :: String -> Int -> Int
  , workspace     :: Int
  , layoutName    :: String
  , windowCount   :: Int
  , focusedWindow :: Int
  }

-- A layout, given the area's x, y, width and height and the number of
-- windows, places them.
type Layout = Env -> Int -> Int -> Int -> Int -> Int -> [Place]

-- What a key binding asks trellis to do (ADR 0059, section 4), in the
-- order of ADR 0065's codes.
data Action
  = FocusNext | FocusPrevious | FocusMaster
  | SwapNext | SwapPrevious | SwapMaster
  | View Int | ShiftTo Int | NextLayout | SetLayout String
  | SetParameter String Int | Adjust String Int
  | Close | NewTerminal | Reload | Pass

-- The layout as trellis calls it.
layout :: Layout -> Host.Layout
layout f parameters focused x y w h count =
  f (environment parameters 0 "" count focused) x y w h count

-- The key bindings as trellis calls them: a function of the key's code
-- and modifiers.
keys :: (Env -> Int -> Int -> [Action]) -> Host.OnKey
keys f parameters shown name count focused key modifiers =
  map encode (f (environment parameters shown name count focused)
                key modifiers)

-- The status text as trellis calls it: a function of the window counts
-- of workspaces 1 to 9. Its parameters are the defaults, since trellis
-- passes none.
status :: ([Int] -> Env -> String) -> Host.Status
status f counts shown name focused =
  f counts (environment [] shown name (countOf shown) focused)
  where
    countOf n | n >= 1 && n <= length counts = counts !! (n - 1)
              | otherwise                    = 0

-- A layout turned on its side: it places the windows in the area with
-- its x and y, and its width and height, swapped, and then swaps them
-- back, so that columns become rows.
mirror :: Layout -> Layout
mirror f env x y w h count = map swap (f env y x h w count)
  where swap (i, a, b, c, d) = (i, b, a, d, c)

environment :: Host.Parameters -> Int -> String -> Int -> Int -> Env
environment parameters shown name count focused = Env
  { parameter     = \key def -> maybe def id (lookup key parameters)
  , workspace     = shown
  , layoutName    = name
  , windowCount   = count
  , focusedWindow = focused
  }

-- An action as trellis reads it (ADR 0065, section 4).
encode :: Action -> Host.Action
encode action = case action of
  FocusNext        -> (1, "", 0)
  FocusPrevious    -> (2, "", 0)
  FocusMaster      -> (3, "", 0)
  SwapNext         -> (4, "", 0)
  SwapPrevious     -> (5, "", 0)
  SwapMaster       -> (6, "", 0)
  View n           -> (7, "", n)
  ShiftTo n        -> (8, "", n)
  NextLayout       -> (9, "", 0)
  SetLayout name   -> (10, name, 0)
  SetParameter p v -> (11, p, v)
  Adjust p d       -> (12, p, d)
  Close            -> (13, "", 0)
  NewTerminal      -> (14, "", 0)
  Reload           -> (15, "", 0)
  Pass             -> (16, "", 0)
