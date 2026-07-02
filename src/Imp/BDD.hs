module Imp.BDD
  ( VarLabel(..)
  , NodeId(..)
  , BDD(..)
  , BDDNode(..)
  ) where

-- | A BDD variable label (index into the variable ordering).
newtype VarLabel = VarLabel { varLabelId :: Int }
  deriving newtype (Eq, Ord, Show)

-- | A BDD node ID (index into the unique table).
newtype NodeId = NodeId { nodeIdInt :: Int }
  deriving newtype (Eq, Ord, Show)

-- | A BDD pointer. We use complemented edges for O(1) negation.
data BDD
  = BDDTrue
  | BDDFalse
  | BDDRef  !NodeId   -- ^ positive reference to a node
  | BDDComp !NodeId   -- ^ complemented (negated) reference
  deriving (Eq, Ord, Show)

-- | Internal BDD node: variable + low child (var=False) + high child (var=True).
data BDDNode = BDDNode
  { bddVar  :: !VarLabel
  , bddLow  :: !BDD
  , bddHigh :: !BDD
  } deriving (Eq, Ord, Show)
