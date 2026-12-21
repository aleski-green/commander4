module BotService (call, CallCommand, BotCallDataQuery) where

import Effects
import qualified MockServices as Mock

call :: FilePath -> String -> RequestId -> CallCommand -> Maybe BotCallDataQuery -> IO Pending
call root owner request command dataQuery =
  Mock.enqueue root (Mock.Request request owner "bot" command dataQuery "bot.completed")
