{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TemplateHaskell    #-}
module Codec.Xlsx.Writer.Internal.Types where

import Codec.Xlsx.LensCompat (makeLenses)
import Codec.Xlsx.Types.Cell (Cell)
import Codec.Xlsx.Types.Common ( RowIndex)
import Data.IntMap.Strict (IntMap)
import GHC.Generics (Generic)


data CellWithIndexedValue = CellWithIndexedValue
  { _icell :: Cell
  , _sharedStringIdx :: Maybe Int -- если Nothing, то Cell используется только как стиль
  } deriving (Eq, Show, Generic)

makeLenses ''CellWithIndexedValue

type CellWithIndexedValueRow = IntMap CellWithIndexedValue

data RowWithIndexedValues = MkRowWithIndexedValues
  { _ri_row_wiv_index   :: !RowIndex  -- ^ Row number
  , _ri_cell_wiv_row    :: CellWithIndexedValueRow
  } deriving stock (Generic, Show)

makeLenses 'MkRowWithIndexedValues
