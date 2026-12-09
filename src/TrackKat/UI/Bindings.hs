-- | How a binding list's box in the window shows the list, as the settings
-- file has it, one binding to a line. Its controls are made by
-- "TrackKat.Gui.Bindings".
module TrackKat.UI.Bindings (listToBox, boxToList, withBinding) where

import Data.Char (toLower)
import Data.List (dropWhileEnd, intercalate)

-- | A box's text for a list.
listToBox :: String -> String
listToBox = intercalate "\r\n" . bindings

-- | The list a box's text gives: commas, as well as lines, separate its
-- bindings.
boxToList :: String -> String
boxToList = intercalate ", " . bindings

-- | A list, as a box or the settings file has it, with a binding added at
-- the end, or Nothing if it has it already, in any case.
withBinding :: String -> String -> Maybe String
withBinding b list
    | map toLower b `elem` map (map toLower) (bindings list) = Nothing
    | otherwise = Just (intercalate ", " (bindings list ++ [b]))

bindings :: String -> [String]
bindings = filter (not . null) . map trim . splitOn (`elem` ",\r\n")
    where
        trim = dropWhileEnd blank . dropWhile blank
        blank c = c == ' ' || c == '\t'
        splitOn sep s = case break sep s of
            (a, _ : rest) -> a : splitOn sep rest
            (a, []) -> [a]
