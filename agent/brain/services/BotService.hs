module BotService (call, CallCommand, BotCallDataQuery(..)) where

import Effects
import qualified MockServices as Mock

call :: FilePath -> String -> RequestId -> CallCommand -> Maybe BotCallDataQuery -> IO Pending
call root owner request command dataQuery =
  Mock.enqueue root (Mock.Request request owner "bot" command (queryText dataQuery) "bot.completed")
  where
    queryText Nothing = Nothing
    queryText (Just (BotCallDataQuery text)) = Just text
