-- | Core decision-diagram types.
--
--   Programs compile to a single multi-terminal binary decision diagram,
--   called an ADD here for short.  Terminals are discrete keys, never
--   numeric values: hash-consing on floating point is unsound (@-0.0@ vs
--   @0.0@, @NaN@) and would tie the diagram structure to one score
--   function.
module Imp.Diagram
  ( VarLabel(..)
  , NodeId(..)
  , Terminal(..)
  , ADD(..)
  , ADDNode(..)
  ) where

-- | A diagram variable label (index into the variable ordering).
newtype VarLabel = VarLabel { unVarLabel :: Int }
  deriving newtype (Eq, Ord, Show)

-- | A diagram node ID (index into the node table).
newtype NodeId = NodeId { unNodeId :: Int }
  deriving newtype (Eq, Ord, Show)

-- | A terminal key: an index into a side table of outcome values, or the
--   evidence-violating terminal.  'Reject' stays distinct from every
--   'Outcome', including outcomes whose score happens to be zero.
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
