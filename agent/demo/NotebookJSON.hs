module NotebookJSON (viewJSON) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Foldable (toList)
import IHaskell.Display (html)

-- Native HTML disclosure controls work without JavaScript or external assets.
viewJSON value = html ("<div style='font-family:monospace;line-height:1.6'>" ++ node True "" (A.toJSON value) ++ "</div>")
  where
    node opened label (A.Object fields) =
      branch opened label "object" (map field (KeyMap.toList fields))
    node opened label (A.Array items) =
      branch opened label "array" (zipWith item [0 :: Int ..] (toList items))
    node _ label scalar = "<div>" ++ escape label ++ "<span style='color:var(--jp-content-link-color,#1670a5)'>" ++ escape (T.unpack (T.decodeUtf8 (BL.toStrict (A.encode scalar)))) ++ "</span></div>"
    field (key, value) = node False (Key.toString key ++ ": ") value
    item index value = node False (show index ++ ": ") value
    branch opened label kind children =
      let expanded = if opened then " open" else ""
          heading = escape label ++ kind ++ " (" ++ show (length children) ++ ")"
      in "<details" ++ expanded ++ "><summary style='cursor:pointer'>" ++ heading ++ "</summary><div style='margin-left:1.4em;border-left:1px solid #aaa;padding-left:0.7em'>" ++ concat children ++ "</div></details>"
    escape = concatMap escapeChar
    escapeChar '&' = "&amp;"
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '"' = "&quot;"
    escapeChar c = [c]
