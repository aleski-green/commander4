module AttentionTrigger (callWithReason, Prompt, ContextRetrievalQuery) where

import Effects
import qualified MockServices as Mock

-- root, automaton and request ID are supplied by the shared runner.
callWithReason :: FilePath -> String -> RequestId -> Prompt -> Maybe ContextRetrievalQuery -> IO Pending
callWithReason root owner request prompt contextQuery =
  Mock.enqueue root (Mock.Request request owner "attention" prompt contextQuery "attention.completed")
