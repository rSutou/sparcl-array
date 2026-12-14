-- | The implementations of the external values of Base.Memory.
module Language.Sparcl.MemoryImpl (
  memoryValues,
  memoryTypes,
) where

import qualified Data.Map as M
import qualified Data.Set as S

import Control.Monad (unless)

import Language.Sparcl.EffectImpl (applyV, unPair)
import Language.Sparcl.Exception (cannotHappen, rtError)
import Language.Sparcl.Name
import Language.Sparcl.Pretty hiding ((<$>))
import Language.Sparcl.Value

memoryModule :: ModuleName
memoryModule = ModuleName "Base.Memory"

nameInMemory :: String -> Name
nameInMemory s = let bn = User s in Original memoryModule bn (Qual memoryModule bn)

memoryValues :: M.Map Name Value
memoryValues =
  M.fromList
    [ (nameInMemory "pureMem", memPure)
    , (nameInMemory "bindMem", memBind)
    , (nameInMemory "runMem", memRun)
    ]

memoryTypes :: S.Set Name
memoryTypes = S.fromList [nameInMemory "Mem"]

unHeapState :: Value -> HeapState
unHeapState (VHSt hs) = hs
unHeapState _ = cannotHappen $ text "Not a heap state"

-- A computation of Mem a is a function from a heap state to a pair of a value
-- of a and a heap state.

-- | pureMem : a -> Mem a
memPure :: Value
memPure = VFun $ \va -> pure $ VFun $ \vh -> pure $ VCon (nameTuple 2) [va, vh]

-- | bindMem : Mem a -> (a -> Mem b) -> Mem b
memBind :: Value
memBind = VFun $ \vm -> pure $ VFun $ \k -> pure $ VFun $ \vh -> do
  (va, vh') <- unPair <$> applyV vm vh
  vm' <- applyV k va
  applyV vm' vh'

-- | runMem : Mem a -> a
memRun :: Value
memRun = VFun $ \vm -> do
  (va, vh) <- unPair <$> applyV vm (VHSt emptyHeapState)
  let hs = unHeapState vh
  unless (isEmptyHeapState hs) $
    rtError $ text "runMem: the heap is not empty at the end:" <+> pprHeapState hs
  pure va
