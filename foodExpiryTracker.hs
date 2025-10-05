{-# LANGUAGE OverloadedStrings #-}

module Main where

-- Import Libraries
import Control.Applicative
import Control.Exception
import Control.Monad
import Control.Monad.State
import Data.Char
import Data.Function
import Data.List
import Data.Maybe
import Data.Monoid
import Data.Ord
import Data.Time.Calendar
import Data.Time.Clock
import Data.Time.Format
import System.Directory
import Text.CSV 
import Text.Read

-- Define data type 
--define new datatype "Category": allow to take one of the five possible value 
data Category = Grains | Protein | Dairy | Vegetables | Fruits deriving (Show, Read, Eq, Enum,Ord) 

--define new datatype "FoodStatus" : with only 2 construtors
data FoodStatus = Active | Expired deriving (Show, Read, Eq)        

--define FoodItem datatype using record syntax
data FoodItem = FoodItem        
    { name            :: String
    , category        :: Category
    , quantity        :: Int
    , daysToConsume   :: Int
    , expiryDate      :: Day
    , purchasedDate   :: Day
    , pricePerUnit    :: Double  
    , status          :: FoodStatus
    } deriving (Show, Read)

--Define typeclass for handling CSV data
--https://book.realworldhaskell.org/read/using-typeclasses.html
class CsvConvertData a where            -- CSVConvertData defined the method for saving to and loading from CSV files
    toCsvRow :: a -> [String]           -- convert type 'a' value to CSV row (list of string)
    fromCsvRow :: [String] -> Maybe a   -- parse the csv row into type 'a' value

    saveToCsv :: FilePath -> [a] -> IO ()   -- save list value of type 'a' to csv file
    loadFromCsv :: FilePath -> IO [a]       -- load list value of type 'a' from csv file

-- Implement CSVConvert typeclass for FoodItem type
instance CsvConvertData FoodItem where
    -- Convert FoodItem to csv row 
    toCsvRow (FoodItem name category quantity daysToConsume expiryDate purchasedDate pricePerUnit status) =
        [name, show category, show quantity, show daysToConsume, show expiryDate, show purchasedDate, show pricePerUnit, show status]

    -- Parse csv row to FoodItem
    -- https://williamyaoh.com/posts/2019-09-16-time-cheatsheet.html 
    -- https://hackage.haskell.org/package/base-4.21.0.0/docs/Data-Maybe.html 
    -- https://learnxbyexample.com/haskell/time-formatting-parsing/
    fromCsvRow [name, categoryStr, quantityStr, daysToConsumeStr, expiryDateStr, purchasedDateStr, pricePerUnitStr, statusStr] =
        FoodItem name
            <$> readMaybe categoryStr
            <*> readMaybe quantityStr
            <*> readMaybe daysToConsumeStr
            <*> parseTimeM True defaultTimeLocale "%Y-%m-%d" expiryDateStr
            <*> parseTimeM True defaultTimeLocale "%Y-%m-%d" purchasedDateStr
            <*> readMaybe pricePerUnitStr
            <*> readMaybe statusStr
    fromCsvRow _ = Nothing      --return nothing if the input row didnt match with the expected format

    -- Implement saveToCsv to save FoodItem to CSV file
    -- https://www.haskell.org/onlinereport/haskell2010/haskellch41.html#x49-32000041
    -- https://wiki.haskell.org/Cookbook/Files
    -- https://www.oreilly.com/library/view/real-world-haskell/9780596155339/ch04.html
    saveToCsv :: FilePath -> [FoodItem] -> IO ()
    saveToCsv filePath items =
        --check if the file exist?
        doesFileExist filePath >>= \fileExists ->     
        --set the CSV header as the file's first row
        let header = [["Name", "Category", "Quantity", "Days to Consume", "Expiry Date", "Purchased Date", "Price per Unit", "Status"]]   
            --convert the FoodItem list to CSV rows
            csvData = map toCsvRow items             
        in if fileExists
        then readFile filePath >>= \content ->                              --read the file content if the file exist                
                if "Name, Category, Quantity, Days to Consume, Expiry Date, Purchased Date, Price per Unit, Status" `isInfixOf` content
                then appendFile filePath ('\n' : Text.CSV.printCSV csvData)        --append new rows only if the header exist in current file
                else writeFile filePath (Text.CSV.printCSV $ header ++ csvData)    --overwrite header & new data if the header x appear / incorrect
        else writeFile filePath (Text.CSV.printCSV $ header ++ csvData)      --create new file with header & data if the file doesn't exist

    -- Implement loadFromCsv to load the FoodItem list from CSV file
    -- https://book.realworldhaskell.org/read/io.html
    -- https://livebook.manning.com/book/get-programming-with-haskell/chapter-24/90 
    -- https://dev.to/jreina/intro-to-the-zip-function
    loadFromCsv :: FilePath -> IO [FoodItem]
    loadFromCsv filePath =
        doesFileExist filePath >>= \fileExists ->          --check whether the file exist?
        if not fileExists
            then return []                                 --return empty list if file doesn't exits
            else readFile filePath >>= \content ->            
                let parsedCsv = parseCSV filePath content  --parse the csv to rows
                in case parsedCsv of                       --process the rows only if the parsing done
                    Right (_:rows) ->
                        let parsed = map fromCsvRow rows   --convert rows to foodItem using fromCSVRows
                            failedRows = [row | (row, Nothing) <- zip rows parsed]      --identify the failed rows
                            validItems = [item | Just item <- parsed]                   --extract value of parsed FoodItem
                        in unless (null failedRows) 
                                (putStrLn $ "Failed to parse rows: " ++ show failedRows) >>
                            return validItems
                    _ -> return []                         --return empty list if parsing totally fails

-- *Helper Function: error handling for save csv file
safeSaveToCsv :: FilePath -> [FoodItem] -> IO ()
safeSaveToCsv filePath items = do
    result <- try (saveToCsv filePath items) :: IO (Either SomeException ())
    case result of
        Left err -> putStrLn $ "Failed to save to " ++ filePath ++ ": " ++ show err
        Right _  -> return () --wont return success message

----------------------------------------------------------------------------------------------------------------------------------------------------------------------------

-- Function: Check and move expired items from active file to expired file
-- https://learnyouahaskell.com/modules#data-list
-- https://www.learnyouahaskell.com/a-fistful-of-monads
-- https://hackage.haskell.org/package/base-4.21.0.0/docs/Data-List.html 
checkAndMoveExpiredItems :: FilePath -> FilePath -> IO ()
checkAndMoveExpiredItems activeFilePath expiredFilePath =
    loadFromCsv activeFilePath >>= \activeItems ->       -- Load active food items from active file
    loadFromCsv expiredFilePath >>= \expiredItems ->     -- Load expired food items from expired file 
    getCurrentDay >>= \currentDate ->                    -- Get current date to determine the items that is expired     
    
    -- Separate the active item to still active and just Expired items
    let (stillActive, justExpired) = partition ((> currentDate) . expiryDate) activeItems
        updatedExpired = justExpired ++ expiredItems     -- update the expired file by append the just Expired items to the existing expired items    
    
    -- Save updated list and summarise output
    in safeSaveToCsv activeFilePath stillActive >>       -- save the still active item back to the active file
       safeSaveToCsv expiredFilePath updatedExpired >>   -- save the updated expired items to the expired file
       putStrLn (show (length justExpired) ++ " expired items moved to the expired file.")  -- print the number of just expired item that are move to expired file

--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------

-- *Helper Functions General 
-- Get the current date as Day value
-- https://learnxbyexample.com/haskell/time/
getCurrentDay :: IO Day
getCurrentDay = utctDay <$> getCurrentTime    --from current time, only extract the day without time 

-- Parse string to Day value
-- https://hackage.haskell.org/package/time-1.14/docs/Data-Time-Format.html
parseDate :: String -> Either String Day --parse the string into day type
parseDate dateStr =
    case parseTimeM True defaultTimeLocale "%Y-%m-%d" dateStr of            --parse using format YYYY-MM-DD
        Just date -> Right date                                             --return 'Day' if successful parsing
        Nothing   -> Left "\nInvalid date format! Please use YYYY-MM-DD."   -- return error message if fail parsing

-- Capitalise first letter of every words
toCapInput :: String -> String --Capitalise the first letter of words 
toCapInput = unwords . map capitalizeWord . words --1st split string to words, capitalisation, join tgt again
  where
    capitalizeWord []     = []                          --return empty list if word is empty
    capitalizeWord (x:xs) = toUpper x : map toLower xs  --capitalize first character and small letter the rest

-- Validation Helpers
-- Validate postive number
validatePositive :: (Ord a, Num a) => a -> Either String a  --make sure the input is positive number
validatePositive x = if x > 0 then Right x else Left "\nValue must be positive!" --return the number if num is postive, return error message if num is negative

-- Validate input date is in future compared to current date
validateFutureDate :: Day -> Day -> Either String Day 
validateFutureDate currentDate date =
    if date > currentDate then Right date else Left "\nDate must be in the future!"     --return the future date if success, return error message if date is present/past

-- *Helper Function : Add Food Items
-- 1.display categories and prompt for index
-- https://www.haskell.org/tutorial/patterns.html
-- https://mmhaskell.com/blog/2022/3/3/using-either-as-a-monad 
promptCategory :: IO Category
promptCategory =
    let categories = [Grains .. Fruits] -- Automatically includes all categories
        displayCategories = mapM_ (\(i, cat) -> putStrLn $ show i ++ ". " ++ show cat) (zip [1..] categories)  --display each category along with their index
        validateCategoryIndex categories input = case readMaybe input of    --validate the user input to make sure input is match with the valid index 
            Just index | index > 0 && index <= length categories -> 
                Right (categories !! (index - 1))     --return the respective category if input valid
            _ -> 
                Left "Invalid index! Please enter a number corresponding to a category."    --return error message if non valid input
    in displayCategories *> prompt "Enter the index of the category: " (validateCategoryIndex categories)

-- *Helper Function: View Active Food
-- 1.filte active food depends on the maximum days to consume
filterActiveFood :: Int -> [FoodItem] -> [FoodItem] 
filterActiveFood maxDays items = filter (\item -> daysToConsume item <= maxDays) items --filter the active food based on the days of consume

-- 2. group active food By Category
groupActiveFoodByCategory :: [FoodItem] -> [(Category, [FoodItem])]
groupActiveFoodByCategory items =
    map (\catGroup -> (category (head catGroup), catGroup))     --create tuple for each group (Category, [FoodItem])
    $ groupBy ((==) `on` category)                              --items is grouped if same category
    $ sortOn category items                                     --sort the items by category before they are grouped

-- 3.Print active food grouped by Category
printActiveGroupedCategory :: (Category, [FoodItem]) -> IO ()
printActiveGroupedCategory (cat, items) =
    putStrLn ("\nCategory: " ++ show cat) *> mapM_ (putStrLn . show) items --print category name -> print each food item for every group

-- 4.Safely parse the string to value *readMaybeEitherString*
readMaybeToEither :: Read a => String -> Either String a
readMaybeToEither input = case readMaybe input of
    Just value -> Right value                       --return parsed value if success
    Nothing    -> Left "\nInvalid input!!!!!"       --return error message if fail

-- *Helper Function: Search Food
-- 1.Find items with input name
findSearchItems :: String -> [FoodItem] -> [FoodItem]
--after turn them into lowercase, compare the food name field 
findSearchItems itemsName = filter (\item -> map toLower (name item) == map toLower itemsName) 

-- *Helper Function: Extend Expiry Food Item
-- 1.Filter and match the food item regarding to the input and display
findMatchingItems :: String -> [FoodItem] -> [FoodItem]
findMatchingItems itemName = filter (\item -> map toLower (name item) == map toLower itemName)

-- 2.Display all foods that allowed to extend their expiry date 
displayItems :: [FoodItem] -> IO ()
displayItems items = do
    putStrLn "\nMatching Food Items:"
    --print each item with its index → pair each item with one index
    mapM_ (\(i, item) -> putStrLn $ show i ++ ". " ++ show item) (zip [1..] items) 

-- 3. Sort By Expiry Date
sortItemsByExpiry :: [FoodItem] -> [FoodItem]
sortItemsByExpiry = sortBy (comparing expiryDate)   --sort the food item by the expiry date

-- *Helper Function: Remove Food Item
-- 1.Generates a numbered list of food items.
numberItems :: [FoodItem] -> [(Int, FoodItem)] 
numberItems = zip [1..]      --pair each food item with one index 

-- 2.Displays a list of numbered food item
displayItemsFold :: [(Int, FoodItem)] -> IO ()
displayItemsFold = mapM_ (\(i, item) -> putStrLn $ show i ++ ". " ++ show item) --print index and details for the food item

-- 3.Remove the food item by following the index and return with latest list and the removed item
removeItem :: Int -> [FoodItem] -> ([FoodItem], Maybe FoodItem)
removeItem index items =
    case splitAt index items of--At the given index, split the list
        (before, item:after) -> (before ++ after, Just item) --remove the item, return & update the list if item is exist following the index
        (before, [])         -> (items, Nothing)             --return ori list and nothing for vice versa

-- 4.Display items with separate numbering for Active and Expired category
displayItemsWithCategory :: [FoodItem] -> [FoodItem] -> IO ()
displayItemsWithCategory active expired =
    putStrLn "\nActive Food Items:" *> 
    mapM_ (\(i, item) -> putStrLn $ "A" ++ show i ++ ". " ++ show item) (zip [1..] active) *> --for active item, numbering start with A
    putStrLn "\nExpired Food Items:" *>
    mapM_ (\(i, item) -> putStrLn $ "E" ++ show i ++ ". " ++ show item) (zip [1..] expired) --for expired item, numbering start with E

-- *Helper Function: Generate Wastage Report
-- 1.Define Data Type for summarising food wastage report
data FoodWastageReport = FoodWastageReport
    { totalQuantity :: Int                   -- Total quantity for expired food items
    , totalCost     :: Double                -- Total cost for expired food items
    , categoryBreakdown :: [(Category, Int)] -- Quantity per category
    }

-- Typeclass implementation
-- 1.Implememt semigroup for FoodWastageReport 
-- https://wiki.haskell.org/index.php?title=Typeclassopedia
instance Semigroup FoodWastageReport where
    (<>) (FoodWastageReport qty1 cost1 breakdown1) (FoodWastageReport qty2 cost2 breakdown2) =
        FoodWastageReport
            (qty1 + qty2)   --mix total quantities
            (cost1 + cost2) --mix total cost
            (mergeBreakdowns breakdown1 breakdown2) --merge the food with same category
      where
        --merge the category breakdown through group and summarise the quantity of the category
        mergeBreakdowns :: [(Category, Int)] -> [(Category, Int)] -> [(Category, Int)]
        mergeBreakdowns xs ys =
            let grouped = groupBy ((==) `on` fst) . sortOn fst $ xs ++ ys   --group by category
            in map (\g -> (fst (head g), sum (map snd g))) grouped          --summarise quantities for each particular category

-- 2.Implement Monoid for foodReport
-- https://serokell.io/blog/whats-that-typeclass-monoid
instance Monoid FoodWastageReport where
    mempty = FoodWastageReport 0 0 [] --empty summarize with zero in quantity, cost & category breakdown

-------------------------------------------------------------------------------------------------
-- State Monad
-- https://wiki.haskell.org/State_Monad
-- https://en.wikibooks.org/wiki/Haskell/Understanding_monads/State

-- Define State Monad: to manages the changes to FoodItem
type FoodState = State ([FoodItem], [FoodItem]) --tuple function of food item: (Active, Expired)

-- *State Monad Function 1
-- 1.Add a food item to the appropriate list (active/expired) in state
addFoodItemState :: FoodItem -> FoodState ()
addFoodItemState item = modify $ \(active, expired) ->
    if status item == Active
        then (item : active, expired) --add the item to active list if it is active
        else (active, item : expired) --add the item to expired list if it is expired

-- *State Monad Function 2
-- 1.Get the active food from the state
viewActiveFoodState :: FoodState [FoodItem]
viewActiveFoodState = gets fst  --fst means extract the active list from state tuple

-- *State Monad Function 3
-- 1. Get the expired food from the state
viewExpiredFoodState :: FoodState [FoodItem]
viewExpiredFoodState = gets snd  --snd means extract the expired list from the state tuple

-- *State Monad Function 5
-- 1. Extend the expiry date of the food item following the given days from input
extendExpiryDateState :: Day -> String -> Int -> State ([FoodItem], [FoodItem]) ()
extendExpiryDateState currentDate itemName days = modify $ \(active, expired) ->
    let
        updatedActive = map (extendIfMatch days itemName) active    --update the expiry date for the items in active list
        (stillExpired, nowActive) =
            partition (\item -> expiryDate item < currentDate)      --regroup following the current date
            $ map (extendIfMatch days itemName) expired             --extend the expiry dates for food items in expired list
    in (nowActive ++ updatedActive, stillExpired)                   --update the state with updated active and updated expired list
  where
    extendIfMatch days targetName item      --extend the expiry date for the respectibe food item
        | name item == targetName = item { expiryDate = addDays (toInteger days) (expiryDate item) } --extend expiry date
        | otherwise = item                  --remain other items

-- *State Monad Function 6
-- 1. Track the quantity of food from state
trackQuantityState :: FoodState ()
trackQuantityState = modify $ \(active, expired) -> 
    let
        --merge the item by same name
        mergeItems :: [FoodItem] -> [FoodItem]
        mergeItems = foldr merge []     

        merge :: FoodItem -> [FoodItem] -> [FoodItem]
        merge item [] = [item]          --add the item if the list is empty
        merge item (x:xs)           
            | map toLower (name item) == map toLower (name x) =
                x { quantity = quantity x + quantity item } : xs --combine quantities for item 
            | otherwise = x : merge item xs                      --or keep current item and continue merge

        mergedActive = mergeItems active    --merge active food item
    in (mergedActive, expired)  --update the state with the merged active list and unchanged expired list

-- 2. display the TrackQuantity 
displayTrackQuantity :: [FoodItem] -> IO ()
displayTrackQuantity activeItems =
    putStrLn "Food Item, Quantity" >>
    mapM_ (\item -> putStrLn $ name item ++ ", " ++ show (quantity item)) activeItems --display the item name with its quantity

-- *State Monad Function 7
removeFoodItemState :: Int -> FoodState ()
removeFoodItemState index = modify $ \(active, expired) ->
    let (newActive, removedFromActive) = removeItem index active    --remove the item from the active list
        (newExpired, removedFromExpired) = removeItem (index - length active) expired   --remove the item from expired list
    in case removedFromActive <|> removedFromExpired of
        Just _ -> (newActive, newExpired)   --update the state with latest lists
        Nothing -> (active, expired)        --leave the state remain if nothing required to remove

----------------------------------------------------------------------------------------------
-- Hardcode expired item to the filepath
hardcodedActiveItems :: [FoodItem]
hardcodedActiveItems =
    [ FoodItem "Sunshine Bread" Grains 4 3 (fromGregorian 2025 12 15) (fromGregorian 2025 1 1) 5.0 Active
    , FoodItem "Carrots" Vegetables 5 7 (fromGregorian 2025 12 20) (fromGregorian 2025 1 1) 0.8 Active
    , FoodItem "Chicken" Protein 3 2 (fromGregorian 2025 12 25) (fromGregorian 2025 1 1) 3.0 Active
    , FoodItem "Eggs" Protein 12 5 (fromGregorian 2025 12 30) (fromGregorian 2025 1 1) 0.2 Active
    , FoodItem "Oat" Grains 10 30 (fromGregorian 2026 1 15) (fromGregorian 2025 1 1) 15.0 Active
    , FoodItem "Dumplings" Protein 10 30 (fromGregorian 2026 5 11) (fromGregorian 2025 1 1) 16.0 Active
    ]


hardcodedExpiredItems :: [FoodItem]
hardcodedExpiredItems =
    [ FoodItem "Milk" Dairy 2 0 (fromGregorian 2024 12 10) (fromGregorian 2024 12 1) 1.5 Expired
    , FoodItem "Cheese" Dairy 1 0 (fromGregorian 2024 12 5) (fromGregorian 2024 11 25) 5.0 Expired
    , FoodItem "Apples" Fruits 10 0 (fromGregorian 2024 12 8) (fromGregorian 2024 12 1) 0.5 Expired
    , FoodItem "Orange" Fruits 6 0 (fromGregorian 2023 12 9) (fromGregorian 2023 12 3) 0.3 Expired
    , FoodItem "Butter Cake" Dairy 3 0 (fromGregorian 2023 12 7) (fromGregorian 2023 12 2) 1.2 Expired
    ]

-- Save hardcoded items to their respective filepath
saveHardcodedItems :: FilePath -> FilePath -> IO ()
saveHardcodedItems activeFilePath expiredFilePath =
    saveToCsv expiredFilePath hardcodedExpiredItems >>= \_ ->
    saveToCsv activeFilePath hardcodedActiveItems >>= \_ ->
    return ()

-- Helper for Repeated Prompts
prompt :: String -> (String -> Either String a) -> IO a
prompt message validator =
    putStrLn message >>     --display prompt message to the user
    getLine >>= \input ->   --get user input as string
    either (\err -> putStrLn err >> prompt message validator) return (validator input) --display error and re-prompt if validation fails // return validated input if success

-- *Main Menu Function for Remove food Item 
-- https://hackage.haskell.org/package/base-4.21.0.0/docs/Text-Read.html
-- https://www.haskell.org/tutorial/patterns.html
removeFoodItemMenu :: FilePath -> FilePath -> ([FoodItem], [FoodItem]) -> IO ([FoodItem], [FoodItem])
removeFoodItemMenu activeFilePath expiredFilePath (active, expired) =
    if null active && null expired      --check whether both of the list are empty?
        then putStrLn "No items to remove!" >> return (active, expired)     --inform the user if nothing to remove
        else displayItemsWithCategory active expired >>                     --in contrast: display active % expired food items
             putStrLn "Enter the code of the food item to remove (e.g., A1 for Active, E1 for Expired), or type 'exit' to cancel:" >>
             getLine >>= \choice ->
             if choice == "exit"    --check whether user change mind to not remove item?
                then putStrLn "Canceling removal operation." >> return (active, expired) 
                else let (newActive, newExpired, removedItem) = case choice of
                            ('A':numStr) | Just num <- readMaybe numStr, num > 0, num <= length active ->
                                let (newList, removed) = removeItem (num - 1) active    --remove the item from active list
                                in (newList, expired, removed)
                            ('E':numStr) | Just num <- readMaybe numStr, num > 0, num <= length expired ->
                                let (newList, removed) = removeItem (num - 1) expired
                                in (active, newList, removed)           --remove the item from expired list
                            _ -> (active, expired, Nothing)             --invalid input → no changes
                     in case removedItem of
                            Just item ->
                                putStrLn ("Item removed: " ++ show item) >>     --inform the user by display the removed item
                                safeSaveToCsv activeFilePath newActive >>       --save updated active list
                                safeSaveToCsv expiredFilePath newExpired >>     --save updated expired list 
                                return (newActive, newExpired)                  --return latest list ^^
                            Nothing ->
                                putStrLn "Invalid choice. Please enter a valid code." >>
                                removeFoodItemMenu activeFilePath expiredFilePath (active, expired) --re-prompt for invalid input

-- *Main Menu Function for Generate Food Report 
generateFoodReport :: FilePath -> FilePath -> ([FoodItem], [FoodItem]) -> IO ()
generateFoodReport activeFilePath expiredFilePath (active, expired) =
    putStrLn "\nChoose an option for generating the food report:" >>
    putStrLn "1. All Active Food Items" >>
    putStrLn "2. All Expired Food Items" >>
    putStrLn "3. Both Active and Expired Food Items" >>
    putStrLn "Food Report desired:" >>
    getLine >>= \choice ->
    case choice of
        "1" -> 
            --generate active food item report
            putStrLn "\nActive Food Report:" >>
            if null active
                then putStrLn "No active food items found."
                else mapM_ print active

        "2" ->
            --generate expired food item report
            putStrLn "\nExpired Food Report:" >>
            if null expired
                then putStrLn "No expired food items found."
                else mapM_ print expired

        "3" ->
            --generate report for both active and expired food items
            putStrLn "\nActive Food Report:" >>
            (if null active
                then putStrLn "No active food items found."
                else mapM_ print active) >>
            putStrLn "\nExpired Food Report:" >>
            (if null expired
                then putStrLn "No expired food items found."
                else mapM_ print expired)

        _ -> putStrLn "Invalid choice. Returning to main menu."

-- *Main menu function for Generate a FoodWastageReport for expired items
generateWastageReport :: [FoodItem] -> FoodWastageReport    
generateWastageReport = mconcat . map foodItemToSummary     --summarize all items
  where
    foodItemToSummary (FoodItem _ category qty _ _ _ price _) =
        FoodWastageReport qty (fromIntegral qty * price) [(category, qty)] --report with total quantity, cost and category
            
----------------------------------------------------------------------------------------------------
-- https://en.wikipedia.org/wiki/ANSI_escape_code
-- https://hackage.haskell.org/package/ansi-terminal-0.5.0/docs/System-Console-ANSI.html
setColor :: String -> String -> String
setColor colorCode text = "\x1b[" ++ colorCode ++ "m" ++ text ++ "\x1b[0m" --apply the specific ANCI color code to the text and reset the formatting ~~

asciiArt :: String
asciiArt = unlines
  [ "  _   _     _   _     _   _     _   _     _   _   _   _     _   _     _   _     _  "
  , " / \\ / \\   / \\ / \\   / \\ / \\   / \\ / \\   / \\ / \\ / \\ / \\   / \\ / \\   / \\ / \\   / \\ "
  , "( F | O | O | D )     ( I | N | V | E | N | T | O | R | Y )    ( S | Y | S | T | E | M )"
  , " \\_/ \\_/   \\_/ \\_/   \\_/ \\_/   \\_/ \\_/   \\_/ \\_/ \\_/ \\_/   \\_/ \\_/   \\_/ \\_/   \\_/ "
  , "              ^^^^^^ ^^^^ ^^^^ ^^^^ ^^^^  ^^^^ ^^^^ ^^^^ ^^^^ ^^^^ "
  , "            ^^^^^^^ ^^^^^^^ ^^^^^^^ ^^^^^^^ ^^^^^^^ ^^^^^^^ ^^^^^^^"
  , "             ^^^^ ^^^^ ^^^^ ^^^^ ^^^^ ^^^^  ^^^^ ^^^^ ^^^^ ^^^^ ^^^^ "
  , "              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ "
  ]

-- Display welcome screen with colours
-- 30 grey, 33 yellow, 32 green, 31 red, 35 purple, 34 blue, 36 light blue, 38 white
displayWelcomeScreen :: IO ()
displayWelcomeScreen = 
    putStrLn "\n" >>
    putStrLn (setColor "36" asciiArt) >> -- light blue color for the ASCII art
    putStrLn (setColor "33" "============================================================================") >>  -- Yellow separator
    putStrLn (setColor "32" "                     Welcome to the Food Inventory System!") >>  -- Green welcome message
    putStrLn (setColor "33" "============================================================================") >>  -- Yellow separator
    putStrLn (setColor "35" "   Manage your food inventory, track expiry dates, and reduce wastage ^=^ ") >> -- Purple informational text
    putStrLn "\nPress Enter to continue..." >>
    getLine >>
    return ()

------------------------------------------------------------------------------------------------------------

-- Main Menu
mainMenu :: FilePath -> FilePath -> IO ()
mainMenu activeFilePath expiredFilePath = do
    
    -- Automatically check and move expired items at the beginning
    checkAndMoveExpiredItems activeFilePath expiredFilePath

    let loop state = do
            putStrLn ""
            putStrLn $ setColor "31" "1. Add Food Item"
            putStrLn $ setColor "33" "2. View Active Food"
            putStrLn $ setColor "32" "3. View Expired Food"
            putStrLn $ setColor "36" "4. Search Food Item"
            putStrLn $ setColor "34" "5. Extend Expiry Date"
            putStrLn $ setColor "35" "6. Track Quantity of Active Food"
            putStrLn $ setColor "31" "7. Remove Food Item"
            putStrLn $ setColor "33" "8. Generate Food Report"
            putStrLn $ setColor "32" "9. Generate Wastage Report"
            putStrLn $ setColor "34" "10. Exit"
            putStrLn "Enter your choice:"
            choice <- getLine

            case choice of
            -- https://hackage.haskell.org/package/transformers-0.6.1.2/docs/Control-Monad-Trans-State-Strict.html
            -- https://wiki.haskell.org/State_Monad
                "1" -> do
                    name <- prompt "\nEnter food name: " (Right . toCapInput)
                    category <- promptCategory
                    quantity <- prompt "\nEnter quantity: " (readMaybeToEither >=> validatePositive)
                    expiryDate <- do
                        currentDate <- getCurrentDay --get current date
                        prompt "\nEnter expiry date (YYYY-MM-DD): " (\dateStr -> parseDate dateStr >>= validateFutureDate currentDate)
                    purchasedDate <- getCurrentDay   --set the purchase date to current date
                    pricePerUnit <- prompt "\nEnter price per unit: " (readMaybeToEither >=> validatePositive)

                    let daysToConsume = fromIntegral $ diffDays expiryDate purchasedDate --calc the days to consume by get the difference btw expiry and purchased date
                    let status = if daysToConsume > 0 then Active else Expired            --determine the status of food item
                    let newItem = FoodItem name category quantity daysToConsume expiryDate purchasedDate pricePerUnit status    --create new "FoodItem" through the calc value

                    let newState = execState (addFoodItemState newItem) state   --update the state by adding the new food item to either active or expired list

                    -- Display success message with details of the added item
                    putStrLn "\nFood items added successfully!"
                    putStrLn "The following items was added:"
                    putStrLn $ "Food item name: " ++ name
                    putStrLn $ "Category: " ++ show category
                    putStrLn $ "Quantity: " ++ show quantity
                    putStrLn $ "Expiry Date: " ++ show expiryDate
                    putStrLn $ "Purchased Date: " ++ show purchasedDate
                    putStrLn $ "Price per Unit: " ++ show pricePerUnit
                    putStrLn $ "Days to Consume: " ++ show daysToConsume
                    putStrLn $ "Status: " ++ show status

                    safeSaveToCsv activeFilePath (fst newState)             -- Save updated active items to active CSV file
                    safeSaveToCsv expiredFilePath (snd newState)            -- Save updated expired items to expired CSV file
                    loop newState      --continue with main menu loop with the new state

                "2" -> do
                    let activeItems = evalState viewActiveFoodState state               --get the active food item from the state
                    putStrLn "Choose an option for active food items:"
                    putStrLn "1. Filter by days to consume"
                    putStrLn "2. Group by category"
                    choice <- getLine
                    case choice of
                        "1" -> do
                            maxDays <- prompt "Enter maximum days to consume: " (readMaybeToEither >=> validatePositive)
                            let filteredItems = filterActiveFood maxDays activeItems    --filter the active food items following maximum days to consume
                            putStrLn ""
                            putStrLn $ unlines $ map show filteredItems                 --display filtered active food items
                        "2" -> do
                            let groupedItems = groupActiveFoodByCategory activeItems    --group the active food through their category
                            putStrLn ""
                            mapM_ printActiveGroupedCategory groupedItems               --display every category with the respective items
                        _ -> putStrLn "Invalid choice!"                                 --handle invalid input by showing error message
                    loop state

                "3" -> do
                    let expiredItems = evalState viewExpiredFoodState state             -- get the expired food item from state
                    let sortedExpiredItems = reverse $ sortItemsByExpiry expiredItems   --sort the expired food item in descending order of expiry date 
                    putStrLn "Expired Food Items (In Expiry date descending order ):"
                    putStrLn $ unlines $ map show sortedExpiredItems                    --print the expired food items in desc order
                    loop state

                "4" -> do
                    itemsName <- prompt "Enter the name of the food item to search: " (Right . toCapInput)
                    
                    --get both active and expired food items from state
                    let activeItems = evalState viewActiveFoodState state
                    let expiredItems = evalState viewExpiredFoodState state

                    --search for matching items in both list
                    let searchingItems = findSearchItems itemsName (activeItems ++ expiredItems)

                    if null searchingItems
                        then putStrLn "No matching food items found in the dataset."    --inform user when no food items searched found
                        else do
                            putStrLn "Your items searching is:"
                            forM_ (zip [1..] searchingItems) $ \(i, item) ->            --display the matching items with its index
                                putStrLn $ show i ++ ". " ++ show item
                    loop state

                "5" -> do
                    itemName <- prompt "Enter the name of the food item to extend expiry: " (Right . toCapInput)
                    currentDate <- getCurrentDay --get current date
                    let matchingActive = findMatchingItems itemName (evalState viewActiveFoodState state) --seek for matching item in active list
                    let matchingExpired = findMatchingItems itemName (evalState viewExpiredFoodState state) --seek for matching item in expired list
                    let allMatching = matchingActive ++ matchingExpired --combine matching item for both list

                    if null allMatching
                        then do
                            putStrLn "No matching food items found in the dataset." --inform user if no items found
                            loop state  --return to main menu loop
                        else do
                            displayItems allMatching    --display the matching item's list
                            chosenIndex <- prompt "\nChoose the item by entering the corresponding number: " (\input -> --prompt user choose item by index
                                case readMaybe input of
                                    Just index | index > 0 && index <= length allMatching -> Right (index - 1)
                                    _ -> Left "\nInvalid choice, please try again.")
                            
                            --retrieve the chosen item from matching item's list
                            let chosenItem = allMatching !! chosenIndex
                            days <- prompt "\nEnter days to extend expiry: " (readMaybeToEither >=> validatePositive)
                            let newState = execState (extendExpiryDateState currentDate (name chosenItem) days) state --update the state with extended expiry date for certain item

                            -- Get the updated item details
                            let updatedActive = evalState viewActiveFoodState newState
                            let updatedExpired = evalState viewExpiredFoodState newState
                            let updatedMatching = findMatchingItems (name chosenItem) (updatedActive ++ updatedExpired)
                            putStrLn "\nUpdated Food Item Details:"
                            mapM_ print updatedMatching -- Print the updated food item details

                            putStrLn "Expiry date successfully updated!"
                            loop newState

                "6" -> do
                    --update the state by tracking the quantity of active food items
                    let newState = execState trackQuantityState state
                    let activeItems = evalState viewActiveFoodState newState --get the updated active food list

                    putStrLn "Track Quantity of Active Food Items:"
                    displayTrackQuantity activeItems
                    loop newState

                "7" -> do
                    --call function for remove food items
                    newState <- removeFoodItemMenu activeFilePath expiredFilePath state
                    loop newState

                "8" -> do
                    generateFoodReport activeFilePath expiredFilePath state
                    loop state

                "9" -> do
                    -- Get expired food items from the state
                    let expiredItems = evalState viewExpiredFoodState state

                    if null expiredItems    --check the avaibility of expired items
                        then putStrLn "No expired items found."     --inform user if no expired items found
                        else do
                            -- Generate summary of expired items using FoodWastageReport
                            let summary = generateWastageReport expiredItems
                            
                            -- Print each expired item
                            putStrLn "\nExpired Food Items:"
                            mapM_ print expiredItems
                            
                            -- Print the wastage report
                            putStrLn "\nFood Wastage Report:"
                            putStrLn $ "Total Quantity of Expired Items: " ++ show (totalQuantity summary)
                            putStrLn $ "Total Cost of Expired Items: " ++ show (totalCost summary)
                            putStrLn "Category Breakdown:"
                            mapM_ (\(cat, qty) -> putStrLn $ show cat ++ ": " ++ show qty) (categoryBreakdown summary)
                    loop state

                "10" -> putStrLn "Goodbye!" --exit the program with bye message
                _    -> putStrLn "Invalid choice!" >> loop state
    
    --Load the initial active and expired food items list frm csv files            
    initialActive <- loadFromCsv activeFilePath     
    initialExpired <- loadFromCsv expiredFilePath   
    
    --Start the main menu loop with the loaded data
    loop (initialActive, initialExpired)

main :: IO ()
main =
    --Define the file path for storing active and expired food items
    let activeFilePath = "activeItems.csv"
        expiredFilePath = "expiredItems.csv"
    
    --display welcome screen with ASCII Art
    in displayWelcomeScreen >>
    
        --save the predefined hardcode above to their corresponded CSV file
       saveHardcodedItems activeFilePath expiredFilePath >>
       
       --lauch the main menu, pass the filepath for active and expired food items
       mainMenu activeFilePath expiredFilePath

--------------------------------------------------------------------------------------------------------------------------------------------------------------
-- Cite for some code references
--"Programming in Haskell" by Graham Hutton
--"Haskell Programming from First Principles" by Christopher Allen and Julie Moronuki
---------------------------------------------------------------------------------------------------------------------------------------------------------------