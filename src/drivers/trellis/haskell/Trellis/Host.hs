-- What trellis and its scripts exchange (ADR 0065, section 2): the types
-- of the functions trellis calls, and of what it passes and gets back.
-- Trellis's Ada side is generated from this module when Rose is built
-- (leander --ada-binding), so a change to the boundary is a change here.
-- A script is written against the library module Trellis, whose
-- adapters give it these types.
module Trellis.Host where

-- A workspace's parameter, by name, such as ("ratio", 50), and all
-- of them.
type Parameter = (String, Int)
type Parameters = [Parameter]

-- A window's place: its index, counting from 1 at the master, then x,
-- y, width and height in the root's pixels.
type Place = (Int, Int, Int, Int, Int)

-- An action: its code (ADR 0065, section 4), a name, and a number. An
-- action that takes no name or number has "" and 0.
type Action = (Int, String, Int)

-- A layout: the shown workspace's parameters, the focused window (0 for
-- none), the area's x, y, width and height, and the number of windows.
type Layout = Parameters -> Int -> Int -> Int -> Int -> Int -> Int -> [Place]

-- The key bindings: the parameters, the shown workspace, its layout's
-- name, its window count, the focused window, then the key's code and
-- modifiers as Rose.Keys gives them.
type OnKey = Parameters -> Int -> String -> Int -> Int -> Int -> Int
          -> [Action]

-- The status text: the window counts of workspaces 1 to 9, the shown
-- workspace, its layout's name, and the focused window.
type Status = [Int] -> Int -> String -> Int -> String
