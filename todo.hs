{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

import System.Directory (doesFileExist)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.List (sortBy)
import Data.Ord (comparing)
import System.IO (withFile, IOMode(..), hFlush, stdout)
import Web.Scotty
import Network.Wai.Middleware.Static
import Data.Aeson (ToJSON, FromJSON)
import GHC.Generics
import Control.Monad.IO.Class (liftIO)
import Data.Text.Lazy (Text, pack)
import Control.Exception (SomeException)

-- ─── Data Model ─────────────────────────────

data Status = Pending | Done deriving (Show, Eq, Ord, Generic)
instance ToJSON Status
instance FromJSON Status

data Task = Task
    { taskIndex    :: Int
    , taskStatus   :: Status
    , taskTitle    :: String
    , taskPriority :: Maybe String
    , taskDeadline :: Maybe String
    } deriving (Eq, Generic)

instance Show Task where
    show (Task i Done t p d) =
        show i ++ " [Done]    " ++ t ++ priorityStr p ++ deadlineStr d
    show (Task i Pending t p d) =
        show i ++ " [Pending] " ++ t ++ priorityStr p ++ deadlineStr d

instance ToJSON Task
instance FromJSON Task

priorityStr :: Maybe String -> String
priorityStr Nothing  = ""
priorityStr (Just x) = " (Priority: " ++ x ++ ")"

deadlineStr :: Maybe String -> String
deadlineStr Nothing  = ""
deadlineStr (Just d) = " (Deadline: " ++ d ++ ")"

fileName :: FilePath
fileName = "tasks.txt"

-- ─── Parsing / Serialising ─────────────────────────

parseLine :: (Int, T.Text) -> [Task]
parseLine (i, line) =
    let parts = T.splitOn "|" line
        status = if "[Done]" `T.isPrefixOf` line then Done else Pending
        title = T.unpack $ T.strip $ T.drop (if status == Done then 6 else 9) (head parts)
        priority = if length parts > 1 then Just (T.unpack $ T.strip $ parts !! 1) else Nothing
        deadline = if length parts > 2 then Just (T.unpack $ T.strip $ parts !! 2) else Nothing
    in [Task i status title priority deadline]

serialise :: Task -> T.Text
serialise (Task _ status t p d) =
    let s = case status of
                Done    -> "[Done]"
                Pending -> "[Pending]"
        parts = [T.pack s <> " " <> T.pack t]
            ++ maybe [] (\x -> [T.pack x]) p
            ++ maybe [] (\x -> [T.pack x]) d
    in T.intercalate " | " parts

-- ─── Load & Save ─────────────────────────────

loadTasks :: IO [Task]
loadTasks = do
    exists <- doesFileExist fileName
    if not exists
        then return []
        else do
            contents <- TIO.readFile fileName
            return [ t | (i, line) <- zip [0..] (T.lines contents), t <- parseLine (i,line) ]

saveTasks :: [Task] -> IO ()
saveTasks tasks =
    withFile fileName WriteMode $ \h -> do
        let reindexed = zipWith (\i t -> t { taskIndex = i }) [0..] tasks
        mapM_ (TIO.hPutStrLn h . serialise) reindexed
        hFlush h

-- ─── Command Functions ───────────────────────

addTask :: String -> Maybe String -> Maybe String -> IO ()
addTask title mPriority mDeadline =
    withFile fileName AppendMode $ \h -> do
        let task = Task 0 Pending title mPriority mDeadline
        TIO.hPutStrLn h (serialise task)
        hFlush h
        putStrLn $ "Task added: \"" ++ title ++ "\"" ++
                   maybe "" (\x -> " (Priority: " ++ x ++ ")") mPriority ++
                   maybe "" (\x -> " (Deadline: " ++ x ++ ")") mDeadline

viewTasks :: IO ()
viewTasks = do
    tasks <- loadTasks
    if null tasks then putStrLn "No tasks yet." else mapM_ (putStrLn . show) tasks

deleteTask :: Int -> IO ()
deleteTask idx = do
    tasks <- loadTasks
    case splitAt idx tasks of
        (_, []) -> putStrLn "Index out of range."
        (before, t:after) -> do
            saveTasks (before ++ after)
            putStrLn $ "Deleted: \"" ++ taskTitle t ++ "\""

markDone :: Int -> IO ()
markDone idx = do
    tasks <- loadTasks
    let updated = [ if taskIndex t == idx then t { taskStatus = Done } else t | t <- tasks ]
    case filter ((== idx) . taskIndex) tasks of
        [] -> putStrLn "Index out of range."
        (_:_) -> saveTasks updated >> putStrLn ("Marked done: " ++ show idx)

clearTasks :: IO ()
clearTasks = saveTasks [] >> putStrLn "All tasks cleared."

sortTasks :: IO ()
sortTasks = do
    tasks <- loadTasks
    let sorted = sortBy (comparing taskTitle) tasks
    saveTasks sorted
    putStrLn "Tasks sorted alphabetically."

filterByStatus :: Status -> IO ()
filterByStatus s = do
    tasks <- loadTasks
    mapM_ (putStrLn . show) $ filter ((== s) . taskStatus) tasks

searchTask :: String -> IO ()
searchTask keyword = do
    tasks <- loadTasks
    let results = filter (\t -> keyword `elem` words (taskTitle t)) tasks
    mapM_ (putStrLn . show) results

-- ─── Web Front-End using Scotty ─────────────

main :: IO ()
main = scotty 3000 $ do
    middleware $ staticPolicy (noDots >-> addBase "static")

    get "/" $ file "static/index.html"

    get "/tasks" $ do
        tasks <- liftIO loadTasks
        json tasks

    post "/tasks" $ do
        title    <- formParam "title"
        priority <- (formParam "priority") `Web.Scotty.catch` (\(_ :: SomeException) -> return "")
        deadline <- (formParam "deadline") `Web.Scotty.catch` (\(_ :: SomeException) -> return "")
        liftIO $ addTask title
                         (if (priority :: String) == "" then Nothing else Just priority)
                         (if (deadline :: String) == "" then Nothing else Just deadline)
        text "OK"

    post "/tasks/done/:idx" $ do
        idx <- pathParam "idx"
        liftIO $ markDone (idx :: Int)
        text "OK"

    delete "/tasks/:idx" $ do
        idx <- pathParam "idx"
        liftIO $ deleteTask (idx :: Int)
        text "OK"

    delete "/tasks" $ do
        liftIO clearTasks
        text "OK"
