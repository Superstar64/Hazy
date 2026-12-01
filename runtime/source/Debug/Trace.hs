module Debug.Trace where

import Data.Text (pack)
import qualified Hazy
import Hazy.Helper (placeholder)

trace :: String -> a -> a
trace = Hazy.trace . pack

traceId :: String -> String
traceId = placeholder

traceShow :: (Show a) => a -> b -> b
traceShow = placeholder

traceShowId :: (Show a) => a -> a
traceShowId = placeholder

traceWith :: (a -> String) -> a -> a
traceWith = placeholder

traceShowWith :: (Show b) => (a -> b) -> a -> a
traceShowWith = placeholder

traceStack :: String -> a -> a
traceStack = placeholder

traceIO :: String -> IO ()
traceIO = placeholder

traceM :: (Applicative f) => String -> f ()
traceM = placeholder

traceShowM :: (Show a, Applicative f) => a -> f ()
traceShowM = placeholder

putTraceMsg :: String -> IO ()
putTraceMsg = placeholder

traceEvent :: String -> a -> a
traceEvent = placeholder

traceEventWith :: (a -> String) -> a -> a
traceEventWith = placeholder

traceEventIO :: String -> IO ()
traceEventIO = placeholder

flushEventLog :: IO ()
flushEventLog = placeholder

traceMarker :: String -> a -> a
traceMarker = placeholder

traceMarkerIO :: String -> IO ()
traceMarkerIO = placeholder
