-- | A progress line for runs long enough to wonder about, from 200 ms on, at 60 frames a
-- | second, wiped at the end:
-- |
-- |   ⠹ ████████████░░░░░░░░░░░░░░░░░░   43/105 files
-- |
-- | The bar shades from purple to pink like Charm's Bubbles, plain under NO_COLOR. Only in a
-- | terminal: output going to a file or a pipe stays clean. A quick run never waits for it.
module Main.Progress (Progress, start, stop, inTerminal) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust)
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Data.DateTime.Instant (unInstant)
import Data.Newtype (un)
import Data.Time.Duration (Milliseconds(..))
import Effect.Now (now)
import Effect.Class (liftEffect)
import Go.IO (IO, forkIO, threadDelay)
import Go.IO.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Go.IO.MVar (MVar, newMVar, putMVar, takeMVar)
import Go.OS (EnvName(..))
import Go.OS as OS
import Go.OS.Stdio (stdoutIsTerminal, writeStderr)

-- | `drawing` is held while a line is drawn or wiped, so the two never interleave.
type Progress = { finished :: IORef Boolean, drawn :: IORef Boolean, drawing :: MVar Unit }

-- | Starts watching the count of checked files out of the total.
start :: Int -> IORef Int -> IO Progress
start total checked = do
  finished <- newIORef false
  drawn <- newIORef false
  drawing <- newMVar unit
  shown <- inTerminal
  colour <- not <<< isJust <$> OS.lookupEnv (EnvName "NO_COLOR") # liftEffect
  when shown do
    void $ forkIO do
      threadDelay (Milliseconds 200.0)
      startedAt <- millisecondsNow
      drawUntilFinished colour { finished, drawn, drawing } { frame: 0, position: 0.0, velocity: 0.0, at: startedAt }
  pure { finished, drawn, drawing }
  where
  -- 60 frames a second; the bar's position follows the real share on a critically damped
  -- spring, as Bubbles does with harmonica, so it glides instead of jumping.
  drawUntilFinished colour progress state = do
    takeMVar progress.drawing
    done <- readIORef progress.finished
    count <- readIORef checked
    at <- millisecondsNow
    let target = if total == 0 then 1.0 else Int.toNumber count / Int.toNumber total
    let next = spring target at state
    unless done do
      write ("\r\x1b[K" <> line colour next count total)
      atomicWriteIORef progress.drawn true
    putMVar progress.drawing unit
    unless done do
      drawnAt <- millisecondsNow
      threadDelay (Milliseconds (max 1.0 (frameMillis - (drawnAt - at))))
      drawUntilFinished colour progress next

-- | Stops the progress line and wipes it if it was drawn, so what comes next starts on a
-- | clean line.
stop :: Progress -> IO Unit
stop { finished, drawn, drawing } = do
  atomicWriteIORef finished true
  takeMVar drawing
  wasDrawn <- readIORef drawn
  when wasDrawn (write "\r\x1b[K")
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

line :: Boolean -> Animation -> Int -> Int -> String
line colour { frame, position } count total =
  spinner <> " " <> bar <> "  " <> padLeft (CodeUnits.length (show total)) (show count) <> "/" <> show total <> " files"
  where
  shown = max 0.0 (min 1.0 position)
  eighths = Int.floor (shown * Int.toNumber (width * 8))
  full = eighths / 8
  partial = eighths `mod` 8

  -- The spinner turns about every 80 ms, as before.
  spinner = paint (Just pink) (frameOf (frame / 5))

  bar = joinWith "" (map cell (Array.range 0 (width - 1)))

  cell index
    | index < full = paint (Just (colourAt index)) "█"
    | index == full && partial > 0 = paint (Just (colourAt index)) (eighth partial)
    | otherwise = paint (Just grey) "░"

  colourAt index = shade (Int.toNumber index / Int.toNumber (width - 1))


  paint = case _ of
    Just rgb | colour -> \text -> "\x1b[38;2;" <> rgb <> "m" <> text <> "\x1b[0m"
    _ -> identity

-- | A block filled from the left by so many eighths, 1 to 7.
eighth :: Int -> String
eighth n = case Array.index [ "▏", "▎", "▍", "▌", "▋", "▊", "▉" ] (n - 1) of
  Just glyph -> glyph
  Nothing -> "█"

-- | Purple to pink, the gradient Bubbles' progress bar uses by default.
shade :: Number -> String
shade t = channel 0x5A 0xEE <> ";" <> channel 0x56 0x6F <> ";" <> channel 0xE0 0xF8
  where
  channel from to = show (Int.round (Int.toNumber from + t * Int.toNumber (to - from)))

pink :: String
pink = "238;111;248"

grey :: String
grey = "96;96;96"

width :: Int
width = 30

frameOf :: Int -> String
frameOf frame = case Array.index frames (frame `mod` Array.length frames) of
  Just glyph -> glyph
  Nothing -> " "
  where
  frames = [ "⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏" ]

-- | The text right-aligned in so many characters, so a growing count doesn't shift the line.
padLeft :: Int -> String -> String
padLeft n text = joinWith "" (Array.replicate (n - CodeUnits.length text) " ") <> text

-- | Whether a progress line can be shown: output goes to a terminal.
inTerminal :: IO Boolean
inTerminal = stdoutIsTerminal # liftEffect

write :: String -> IO Unit
write text = void (writeStderr text # liftEffect)
