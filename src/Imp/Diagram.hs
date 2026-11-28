-- | Core ADD types.
module Imp.Diagram
  ( VarLabel(..)
  , NodeId(..)
  , Terminal(..)
  , ADD(..)
  , ADDNode(..)
  ) where

-- | An ADD variable label (index into the variable ordering).
newtype VarLabel = VarLabel { unVarLabel :: Int }
  deriving newtype (Eq, Ord, Show)

-- | An ADD node ID (index into the node table).
newtype NodeId = NodeId { unNodeId :: Int }
  deriving newtype (Eq, Ord, Show)

-- | An ADD terminal: an index into the outcome table, or evidence violation.
data Terminal = Outcome !Int | Reject
  deriving stock (Eq, Ord, Show)

-- | An ADD pointer: a terminal or a node reference.
data ADD = ADDTerm !Terminal | ADDRef !NodeId
  deriving stock (Eq, Ord, Show)

-- | Internal ADD node: variable, low child, and high child.
data ADDNode = ADDNode
  { addVar  :: !VarLabel
  , addLow  :: !ADD
  , addHigh :: !ADD
  } deriving stock (Eq, Ord, Show)
