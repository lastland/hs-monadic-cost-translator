module ManualNaming where

import qualified Memorist.Memorist as Runtime

unused :: Runtime.ThName -> Runtime.ThName
unused = Runtime.nnext
