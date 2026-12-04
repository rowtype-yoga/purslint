-- | A progress line for runs long enough to wonder about, from 200 ms on, at 60 frames a
-- | second, wiped at the end:
-- |
-- |   ⠹ ████████████████░░░░░░░░░░░░░░░░░░░░░░░░░░░   43/105 files    212 found
-- |
-- | The bar shades from neon yellow-green to a bluish neon green, plain under NO_COLOR. Only in a
-- | terminal: output going to a file or a pipe stays clean. A quick run never waits for it.
module Main.Progress (Progress, start, stop, inTerminal) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.String (Pattern(..), joinWith)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.DateTime.Instant (unInstant)
import Data.Newtype (un)
import Data.Number (cos, pi, pow, sin)
import Data.Time.Duration (Milliseconds(..))
import Effect.Now (now)
import Effect.Class (liftEffect)
import Go.IO (IO, forkIO, threadDelay)
import Go.IO.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Go.IO.MVar (MVar, newMVar, putMVar, takeMVar)
import Go.OS (Arg(..), EnvName(..))
import Go.OS.Exec (Program(..), command, run)
import Go.OS as OS
import Go.OS.Stdio (stdoutIsTerminal, writeStderr)

-- | `drawing` is held while a line is drawn or wiped, so the two never interleave.
type Progress = { finished :: IORef Boolean, drawn :: IORef Boolean, drawing :: MVar Unit }

-- | Starts watching how many of the files are checked and how many findings they had.
start :: Int -> IORef { files :: Int, warnings :: Int } -> IO Progress
start total checked = do
  finished <- newIORef false
  drawn <- newIORef false
  drawing <- newMVar unit
  shown <- inTerminal
  colour <- not <<< isJust <$> OS.lookupEnv (EnvName "NO_COLOR") # liftEffect
  when shown do
    void $ forkIO do
      threadDelay (Milliseconds 200.0)
      columns <- terminalColumns
      startedAt <- millisecondsNow
      drawUntilFinished (line colour columns) { finished, drawn, drawing } { frame: 0, position: 0.0, velocity: 0.0, at: startedAt }
  pure { finished, drawn, drawing }
  where
  -- 60 frames a second; the bar's position follows the real share on a critically damped
  -- spring, as Bubbles does with harmonica, so it glides instead of jumping.
  drawUntilFinished draw progress state = do
    takeMVar progress.drawing
    done <- readIORef progress.finished
    so <- readIORef checked
    at <- millisecondsNow
    let target = if total == 0 then 1.0 else Int.toNumber so.files / Int.toNumber total
    let next = spring target at state
    unless done do
      -- In one write, inside the terminal's synchronized output, drawn over the old line and
      -- only then cleared to its end: the line is never seen half drawn or empty.
      write (beginFrame <> "\r" <> draw next so total <> "\x1b[K" <> endFrame)
      atomicWriteIORef progress.drawn true
    putMVar progress.drawing unit
    unless done do
      drawnAt <- millisecondsNow
      threadDelay (Milliseconds (max 1.0 (frameMillis - (drawnAt - at))))
      drawUntilFinished draw progress next

-- | Stops the progress line and wipes it if it was drawn, so what comes next starts on a
-- | clean line.
stop :: Progress -> IO Unit
stop { finished, drawn, drawing } = do
  atomicWriteIORef finished true
  takeMVar drawing
  wasDrawn <- readIORef drawn
  when wasDrawn (write (beginFrame <> "\r\x1b[K" <> endFrame))
  putMVar drawing unit

millisecondsNow :: IO Number
millisecondsNow = (\instant -> un Milliseconds (unInstant instant)) <$> now # liftEffect

type Animation = { frame :: Int, position :: Number, velocity :: Number, at :: Number }

frameMillis :: Number
frameMillis = 1000.0 / 60.0

-- | Moves a spring with angular frequency 18 and damping ratio 1, Bubbles' defaults, on by
-- | the time that really passed, in steps of at most 1/240 s: a late frame shows the bar
-- | where it should be by now instead of slowing it down.
spring :: Number -> Number -> Animation -> Animation
spring target at animation = (go (min 0.25 ((at - animation.at) / 1000.0)) animation) { frame = animation.frame + 1, at = at }
  where
  go remaining state
    | remaining <= 0.0 = state
    | otherwise = do
        let dt = min remaining (1.0 / 240.0)
        let acceleration = frequency * frequency * (target - state.position) - 2.0 * frequency * state.velocity
        let velocity = state.velocity + acceleration * dt
        go (remaining - dt) state { position = state.position + velocity * dt, velocity = velocity }
  frequency = 18.0

-- | The spinner, then the bar across what the counts leave of the terminal's width.
line :: Boolean -> Int -> Animation -> { files :: Int, warnings :: Int } -> Int -> String
line colour columns { frame, position } so total =
  spinner <> " " <> bar <> counts
  where
  counts = "  " <> padLeft (CodeUnits.length (show total)) (show so.files) <> "/" <> show total <> " files  "
    <> padLeft 5 (show so.warnings) <> " found"
  -- One column spare: writing into the last one makes some terminals wrap.
  width = max 10 (columns - 3 - CodeUnits.length counts)

  shown = max 0.0 (min 1.0 position)
  eighths = Int.floor (shown * Int.toNumber (width * 8))
  full = eighths / 8
  partial = eighths `mod` 8

  -- The spinner turns about every 80 ms.
  spinner = painted [ { rgb: accent, glyph: frameOf (frame / 5) } ]

  bar = painted (map cell (Array.range 0 (width - 1)))

  -- Done cells are full blocks; the rest is the track, a dark background. The cell at the
  -- tip draws its eighth block on that same background, so it joins both sides seamlessly.
  cell index
    | index < full = { rgb: colourAt index, glyph: "█" }
    | index == full && partial > 0 = { rgb: colourAt index <> ";48;2;" <> track, glyph: eighth partial }
    | otherwise = { rgb: "0;0;0;48;2;" <> track, glyph: " " }

  colourAt index = shade (Int.toNumber index / Int.toNumber (width - 1))

  -- A colour code only where the colour changes, one reset at the end: the track and the
  -- counts cost no escape codes per cell.
  painted cells
    | colour = (foldl paintCell { text: "", current: "" } cells).text <> "\x1b[0m"
    | otherwise = joinWith "" (map (\{ glyph } -> if glyph == " " then "░" else glyph) cells)

  paintCell so { rgb, glyph }
    | rgb == so.current = so { text = so.text <> glyph }
    | otherwise = { text: so.text <> "\x1b[0;38;2;" <> rgb <> "m" <> glyph, current: rgb }

-- | Synchronized output (mode 2026): terminals that know it show a frame only once it is
-- | complete; the others ignore it.
beginFrame :: String
beginFrame = "\x1b[?2026h"

endFrame :: String
endFrame = "\x1b[?2026l"

-- | A block filled from the left by so many eighths, 1 to 7.
eighth :: Int -> String
eighth n = case Array.index [ "▏", "▎", "▍", "▌", "▋", "▊", "▉" ] (n - 1) of
  Just glyph -> glyph
  Nothing -> "█"

-- | Neon yellow-green to a bluish neon green, interpolated in OKLCH so the shades step evenly.
shade :: Number -> String
shade t = rgbOf (0.93 + t * (0.85 - 0.93)) (0.22 + t * (0.16 - 0.22)) (122.0 + t * (178.0 - 122.0))

-- | An OKLCH colour as an sRGB `r;g;b` escape argument, clipped into the sRGB gamut.
rgbOf :: Number -> Number -> Number -> String
rgbOf lightness chroma hue = channel red <> ";" <> channel green <> ";" <> channel blue
  where
  radians = hue * pi / 180.0
  a = chroma * cos radians
  b = chroma * sin radians
  l = cube (lightness + 0.3963377774 * a + 0.2158037573 * b)
  m = cube (lightness - 0.1055613458 * a - 0.0638541728 * b)
  s = cube (lightness - 0.0894841775 * a - 1.2914855480 * b)
  red = 4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s
  green = -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s
  blue = -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s
  cube x = x * x * x
  channel linear = show (Int.round (255.0 * gamma (max 0.0 (min 1.0 linear))))
  gamma x = if x <= 0.0031308 then 12.92 * x else 1.055 * pow x (1.0 / 2.4) - 0.055

-- | The spinner takes the gradient's greener end.
accent :: String
accent = shade 1.0

-- | The track the bar runs on: a dark, faintly green grey.
track :: String
track = rgbOf 0.30 0.02 160.0


frameOf :: Int -> String
frameOf frame = case Array.index frames (frame `mod` Array.length frames) of
  Just glyph -> glyph
  Nothing -> " "
  where
  frames = [ "⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏" ]

-- | The text right-aligned in so many characters, so a growing count doesn't shift the line.
padLeft :: Int -> String -> String
padLeft n text = joinWith "" (Array.replicate (n - CodeUnits.length text) " ") <> text

-- | The terminal's width in columns, from `stty size`; 80 where that can't tell or says 0.
terminalColumns :: IO Int
terminalColumns = do
  result <- run (command (Program "sh") [ Arg "-c", Arg "stty size < /dev/tty" ]) # liftEffect
  pure case result of
    Right output | Just columns <- Array.last (String.split (Pattern " ") (String.trim output.stdout)) >>= Int.fromString, columns >= 20 -> columns
    _ -> 80

-- | Whether a progress line can be shown: output goes to a terminal.
inTerminal :: IO Boolean
inTerminal = stdoutIsTerminal # liftEffect

write :: String -> IO Unit
write text = void (writeStderr text # liftEffect)
