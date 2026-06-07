import Text.HTML.TagSoup

-- Test the malformed HTML fix - simple approach
fixMalformedHtml :: String -> String
fixMalformedHtml html = 
    -- Simple fix: replace pattern <B>text<B> with <B>text</B>
    fixMalformedBPattern html
  where
    fixMalformedBPattern :: String -> String
    fixMalformedBPattern str = 
        -- Look for pattern: <B> followed by non-< characters followed by <B>
        case break (== '<') str of
            (before, "") -> before  -- No more tags
            (before, '<':'B':'>':rest) -> 
                -- Found opening <B>, look for content and malformed <B>
                case extractContentAndMalformedB rest of
                    Nothing -> before ++ "<B>" ++ fixMalformedBPattern rest
                    Just (content, after) -> 
                        before ++ "<B>" ++ content ++ "</B>" ++ fixMalformedBPattern after
            (before, c:rest) -> 
                before ++ [c] ++ fixMalformedBPattern rest
    
    extractContentAndMalformedB :: String -> Maybe (String, String)
    extractContentAndMalformedB str = 
        case break (== '<') str of
            (content, '<':'B':'>':rest) -> Just (content, rest)  -- Found malformed closing
            _ -> Nothing  -- No malformed closing found

main = do
    let testHtml = "<td width=\"237\" class=\"DataStub\"><B>U.S.<B></td>"
        fixed = fixMalformedHtml testHtml
    
    putStrLn "=== HTML FIX TEST ==="
    putStrLn $ "Original: " ++ testHtml
    putStrLn $ "Fixed:    " ++ fixed
    putStrLn $ "Tags before fix: " ++ show (parseTags testHtml)
    putStrLn $ "Tags after fix:  " ++ show (parseTags fixed)