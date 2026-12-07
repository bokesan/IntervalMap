{- |
Module      :  Data.IntervalMap
Copyright   :  (c) Christoph Breitkopf 2011
License     :  BSD-style
Maintainer  :  chbreitkopf@gmail.com
Stability   :  experimental
Portability :  portable

An implementation of maps from intervals to values. The key intervals may
overlap, and the implementation contains efficient search functions
for all keys containing a point or overlapping an interval.
Closed, open, and half-open intervals can be contained in the same map.

This module re-exports the value lazy "Data.IntervalMap.Lazy" API.
For value strict functions, use "Data.IntervalMap.Strict".
-}
module Data.IntervalMap
    ( module Data.IntervalMap.Lazy
    ) where

import Data.IntervalMap.Lazy
