module Hickory.Vulkan.Core.Framing where

import qualified Data.Vector as V
import Data.List (transpose)

-- |A mutable resource used to create a frame. Consecutive frames need separate copies of
-- the resource. (For example, if a buffer is modified while rendering
-- a frame, a frame already in flight shouldn't be affected.)

type FramedResource a = V.Vector a

framesInFlight :: Int
framesInFlight = 2

resourceForFrame :: Int -> FramedResource a -> a
resourceForFrame i v = v V.! (fromIntegral i `mod` V.length v)

frameResource :: Monad m => m a -> m (FramedResource a)
frameResource = V.replicateM framesInFlight

-- This resource is read-only, so it can be duplicated across all frames
unframedResource :: a -> FramedResource a
unframedResource = V.replicate framesInFlight

withResourceForFrame :: Int -> FramedResource a -> (a -> b) -> b
withResourceForFrame i r f = f (resourceForFrame i r)

zipFramedResources :: [V.Vector a] -> V.Vector [a]
zipFramedResources = V.fromList . transpose . fmap V.toList

