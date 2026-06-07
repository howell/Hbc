import Text.HTML.TagSoup
import Data.List (find)
import Data.Char (toLower, isSpace)
import Data.Maybe (isJust)

-- Copy just the extractEiaDataCells function locally to avoid module dependencies
eiaExpectedDataColumns :: Int
eiaExpectedDataColumns = 12

-- Test HTML excerpt from the actual page
testHTML = unlines [
    "<tr class=\"DataRow\">",
    "    <td width=\"240\" class=\"DataStub\">",
    "        <table border=\"0\" cellspacing=\"0\" cellpadding=\"0\" class=\"data2\">",
    "            <tr>",
    "                <td width=\"3\"></td>",
    "                <td width=\"237\" class=\"DataStub\">PADD 1</td>",
    "            </tr>",
    "        </table>",
    "    </td>",
    "    <TD class=DataA> </TD>",
    "    <TD class=DataA> </TD>",
    "    <TD class=DataA><a href=./hist/LeafHandler.ashx?n=PET&s=M_EPOOXE_YNP_R10_MBBL&f=M class=data1>374</a></TD>",
    "    <TD class=DataA> </TD>",
    "    <TD class=DataA><a href=./hist/LeafHandler.ashx?n=PET&s=MFEIM_R10-Z00_1&f=M class=data1>-</a></TD>",
    "    <TD class=DataA><a href=./hist/LeafHandler.ashx?n=PET&s=M_EPOOXE_VNR_R10-Z0P_MBBL&f=M class=data1>10,101</a></TD>",
    "    <TD class=DataA><a href=./hist/LeafHandler.ashx?n=PET&s=M_EPOOXE_VUA_R10_MBBL&f=M class=data1>352</a></TD>",
    "    <TD class=DataS><a href=./hist/LeafHandler.ashx?n=PET&s=M_EPOOXE_SCG_R10_MBBL&f=M class=data1>266</a></TD>",
    "    <TD class=DataS><a href=./hist/LeafHandler.ashx?n=PET&s=MFERIP11&f=M class=data1>10,371</a></TD>",
    "    <TD class=DataS><a href=./hist/LeafHandler.ashx?n=PET&s=M_EPOOXE_EEX_R10-Z00_MBBL&f=M class=data1>190</a></TD>",
    "    <TD class=DataS><a href=./hist/LeafHandler.ashx?n=PET&s=M_EPOOXE_VPP_R10_MBBL&f=M class=data1>0</a></TD>",
    "    <TD class=DataA><a href=./hist/LeafHandler.ashx?n=PET&s=MFESTP11&f=M class=data1>7,885</a></TD>",
    "</tr>"
  ]

-- Simple extraction for testing - look for consecutive TDs in the TR
extractConsecutiveTDs :: [Tag String] -> [String]
extractConsecutiveTDs tags = 
    let allTRs = sections (~== ("<tr" :: String)) tags
        expectedTDs = eiaExpectedDataColumns + 1
        targetTR = find (hasExpectedTDs expectedTDs) allTRs
    in case targetTR of
        Nothing -> []
        Just tr -> extractAllTDValues tr
  where
    hasExpectedTDs n trTags = 
        let consecutiveTDs = findConsecutiveTDs trTags 0 []
        in length consecutiveTDs == n
    
    findConsecutiveTDs :: [Tag String] -> Int -> [[Tag String]] -> [[Tag String]]
    findConsecutiveTDs [] _ acc = acc
    findConsecutiveTDs (tag:rest) depth acc = 
        case tag of
            TagOpen tagName _ | depth == 1 && map toLower tagName == "td" ->
                let (tdContent, remaining) = extractTDSection (tag:rest) 0
                in findConsecutiveTDs remaining depth (acc ++ [tdContent])
            TagOpen tagName _ -> 
                let newDepth = depth + 1
                in findConsecutiveTDs rest newDepth acc
            TagClose tagName | map toLower tagName == "tr" -> 
                let newDepth = max 0 (depth - 1)
                in findConsecutiveTDs rest newDepth acc
            TagClose _ -> findConsecutiveTDs rest depth acc
            _ -> findConsecutiveTDs rest depth acc
    
    extractTDSection [] _ = ([], [])
    extractTDSection (tag:rest) depth = 
        case tag of
            TagOpen "td" _ | depth == 0 -> 
                let (content, remaining) = extractTDSection rest 1
                in (tag:content, remaining)
            TagOpen "TD" _ | depth == 0 -> 
                let (content, remaining) = extractTDSection rest 1
                in (tag:content, remaining)
            TagClose "td" | depth == 1 -> ([tag], rest)
            TagClose "TD" | depth == 1 -> ([tag], rest)
            TagOpen _ _ -> 
                let (content, remaining) = extractTDSection rest (depth + 1)
                in (tag:content, remaining)
            TagClose _ -> 
                let (content, remaining) = extractTDSection rest (depth - 1)
                in (tag:content, remaining)
            _ -> 
                let (content, remaining) = extractTDSection rest depth
                in (tag:content, remaining)
                
    extractAllTDValues trTags = 
        let allTDs = findConsecutiveTDs trTags 0 []
            values = map extractTDValue allTDs
        in values
    
    extractTDValue tdTags = 
        -- Try data1 links first
        let data1Links = filter isData1Link (sections (~== ("<a" :: String)) tdTags)
        in case data1Links of
            (linkSection:_) -> 
                let content = innerText linkSection
                    cleaned = filter (not . isSpace) content
                in if null cleaned || cleaned == "-" then "" else cleaned
            -- Try DataStub for area column
            [] -> 
                let dataStubTDs = filter isDataStubTD (sections (~== ("<td" :: String)) tdTags ++ sections (~== ("<TD" :: String)) tdTags)
                in case dataStubTDs of
                    (stubTD:_) -> 
                        let content = innerText stubTD
                            trimmed = reverse (dropWhile isSpace (reverse (dropWhile isSpace content)))
                        in if null trimmed then "" else trimmed
                    [] -> 
                        let content = innerText tdTags
                            cleaned = filter (not . isSpace) content
                        in if null cleaned then "" else cleaned
      where
        isData1Link linkSection = 
            case linkSection of
                [] -> False
                (TagOpen "a" attrs : _) -> 
                    case lookup "class" attrs of
                        Just className -> "data1" == className  -- exact match
                        Nothing -> False
                _ -> False
        
        isDataStubTD tdSection =
            case tdSection of
                [] -> False
                (TagOpen _ attrs : _) -> 
                    case lookup "class" attrs of
                        Just className -> "DataStub" == className  -- exact match  
                        Nothing -> False
                _ -> False

main = do
    let tags = parseTags testHTML
        result = extractConsecutiveTDs tags
    
    putStrLn "=== TESTING HTML EXCERPT ==="
    putStrLn $ "Parsed tags count: " ++ show (length tags)
    putStrLn $ "Extracted values (" ++ show (length result) ++ "): " ++ show result
    putStrLn $ "Expected (13): [\"PADD 1\",\"\",\"\",\"374\",\"\",\"\",\"10,101\",\"352\",\"266\",\"10,371\",\"190\",\"0\",\"7,885\"]"