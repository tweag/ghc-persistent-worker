{-# LANGUAGE CPP #-}

-- | Compatibility with GHCs that have bytecode artifact support.
module Types.Compat.Gbc where

import GHC.ByteCode.Types (CompiledByteCode)

#if defined(GBC)

import GHC.Linker.Types (LinkableWith (..), ModuleByteCode (..))

#else

import GHC.Linker.Types (Linkable, linkableBCOs)

#endif

#if defined(GBC)

-- | The type of 'GHC.Unit.Home.ModInfo.homeMod_bytecode'.
type HomeByteCode = LinkableWith ModuleByteCode

-- | The compiled bytecode contained in a home module's bytecode linkable.
homeByteCodeCompiled :: HomeByteCode -> [CompiledByteCode]
homeByteCodeCompiled l = [l.linkableParts.gbc_compiled_byte_code]

#else

-- | The type of 'GHC.Unit.Home.ModInfo.homeMod_bytecode'.
type HomeByteCode = Linkable

-- | The compiled bytecode contained in a home module's bytecode linkable.
homeByteCodeCompiled :: HomeByteCode -> [CompiledByteCode]
homeByteCodeCompiled = linkableBCOs

#endif
