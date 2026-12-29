module Multithreading where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Exception

import qualified Data.Vector.Unboxed as DVU

-- *********** простейший запуск задач параллельно ************
--
-- ожидание проходит через ячейку синхронизации MVar

runSimpleThreads :: IO ()
runSimpleThreads = do
    box1 <- newEmptyMVar
    box2 <- newEmptyMVar

    _ <- runSimpleThread1 box1
    _ <- runSimpleThread2 box2

    putStrLn "Главный поток продолжает работу"

    takeMVar box1 >>= (\x -> print x)
    takeMVar box2 >>= (\x -> print x)


runSimpleThread1 :: (MVar Int) -> IO ThreadId
runSimpleThread1 result_box = forkIO $ do
    threadDelay 1000000
    putMVar result_box (1000 :: Int)


runSimpleThread2 :: (MVar Int) -> IO ThreadId
runSimpleThread2 result_box= forkIO $ do
    threadDelay 2000000
    putMVar result_box (2000 :: Int)


-- ************ параллельное выполнение двух задач ************


taskIdle :: String -> IO String
taskIdle name = do
    threadDelay 1000000
    let msg = "task complete: " ++ name
    print msg
    pure msg


runParallelTwoTasks :: IO ()
runParallelTwoTasks = do
    results <- concurrently (taskIdle "A") (taskIdle "B")
    print results


-- ********* параллельное выполнение задач из списка **********
--
-- результаты сохраняют порядок входного списка, назависимо
-- от порядка выполнения задач
--
-- "task complete: 2"
-- "task complete: 1"
-- "task complete: 3"
-- ("task complete: 1","task complete: 2","task complete: 3")


-- Подойдет, если нужно выполнять разные задачи
-- с разными возвращаемыми типами
runParallelManyTasks1 :: IO ()
runParallelManyTasks1 = do
    results <- runConcurrently $
        (,,)
            <$> Concurrently (taskIdle "1")
            <*> Concurrently (taskIdle "2")
            <*> Concurrently (taskIdle "3")
    print results


-- Подойдет, если нудно выполнить одну и ту же
-- задачу на разных входных данных
runParallelManyTasks2 :: IO ()
runParallelManyTasks2 = do
    results <- mapConcurrently taskIdle ["1", "2", "3"]
    print results


-- ************* параллельные тяжелые вычисления **************
--
--                   суммарное процессорное время
--                   |
--                   |           реальное время выполнения
--                   ↓           ↓
-- INIT    time    0.004s  (  0.002s elapsed)
-- MUT     time    9.646s  (  2.542s elapsed)
-- GC      time    0.002s  (  0.001s elapsed)
-- EXIT    time    0.002s  (  0.000s elapsed)
-- Total   time    9.653s  (  2.545s elapsed)
--
-- Средняя загрузка процессора (при -N8): 9.653 / 2.545 = 3.792
--
-- Если запустить исполняемый файл при помощи команды:
--     cabal run exe:haskell-playground -- +RTS -N8 -s -RTS
-- со значениями от -N1 до -N8, то можно увидеть действие закона Амдала:
--     S(N) = 1 / ((1 - P) + P / N)
-- где S это теоритическое ускорение,
-- P это доля распаралеливаемых вычислений,
-- а N это количество воркеров (исполнителей)


heavyComputation :: Int -> Double
heavyComputation seed =
    let
        size = 20000000
        numbers = DVU.generate size (\i -> fromIntegral (i + seed) :: Double)
        step1 = DVU.map (\x -> sin x + cos x) numbers
        step2 = DVU.filter (> 0) step1
        step3 = DVU.map (\x -> sqrt x + exp x) step2
        result = DVU.foldl' (+) 0 step3
    in
        result


taskHeavyComp :: Int -> IO Double
taskHeavyComp seed = do
    putStrLn $ "Task started: " ++ show seed
    result <- evaluate (heavyComputation seed)
    putStrLn $ "Task completed: " ++ show seed
    pure result


runParallelHeavyTasks :: IO ()
runParallelHeavyTasks = do
    results <- mapConcurrently taskHeavyComp [1..8]
    print results
