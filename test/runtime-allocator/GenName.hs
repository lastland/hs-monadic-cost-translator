module GenName (attempt) where

import qualified Memorist.Memorist as Runtime

attempt :: Runtime.MemoristM Runtime.ThName
attempt = Runtime.genName
