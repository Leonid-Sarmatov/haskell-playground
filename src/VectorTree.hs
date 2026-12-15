{-|
Представление дерева через векторы значений, индексов родителей
и левых соседей вдохновлено материалами Aaron W. Hsu:

* "High-performance Tree Wrangling, the APL Way", Dyalog '18:
  <https://www.youtube.com/watch?v=hzPd3umu78g>

* "A Data Parallel Compiler Hosted on the GPU",
  диссертация, Indiana University, 2019:
  <https://hdl.handle.net/2022/24749>

Этот модуль исследует указанные идеи средствами Haskell, ST и vector.
-}

module VectorTree where

import Control.Monad.ST ( ST, runST )
import Control.Monad ( foldM, forM_ )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT(..))

import qualified Data.Vector.Mutable as M
import qualified Data.Vector as V


-- ********************* векторное дерево *********************


-- Тип для векторного дерева
data VecTree s x = VecTree
    { parent :: M.MVector s Int
    , left   :: M.MVector s Int
    , values :: M.MVector s x
    }


-- Конструктор дерева, создает корневой узел
makeVecTree :: String -> ST s (VecTree s String)
makeVecTree x = do
    ps <- M.replicate 1 0
    ls <- M.replicate 1 0
    vs <- M.replicate 1 x
    pure (
        VecTree
            { parent = ps
            , left = ls
            , values = vs })


-- Количество элементов в дереве
vecTreeSize :: (VecTree s String) -> Int
vecTreeSize vec_tree = M.length (values vec_tree)


-- Направление поиска (от начала или от конца)
data VecTreeIterDir = Forward | Reverse


-- Поиск индекса элемента по условию
vecTreeFindWhere :: VecTreeIterDir -> (VecTree s String) -> (Int -> ST s Bool) -> ST s (Maybe Int)
vecTreeFindWhere direction vec_tree condition =
    let
        tree_size = vecTreeSize vec_tree
        (start, step) = case direction of
            Forward -> (0, 1)
            Reverse -> (tree_size - 1, -1)
        findIndex i
            | i < 0 || tree_size <= i = return Nothing
            | otherwise = do
                found <- condition i
                if found
                    then return (Just i)
                    else findIndex (i + step)
    in findIndex start


-- Модифицировать элементы векторного дерева
vecTreeMap_ :: (String -> String) -> VecTree s String -> ST s ()
vecTreeMap_ f vec_tree =
    forM_ [0 .. vecTreeSize vec_tree - 1] (\i -> M.modify (values vec_tree) f i)


-- Индекс родителя элемента
vecTreeFindNodeIndex :: (VecTree s String) -> String -> ST s (Maybe Int)
vecTreeFindNodeIndex tree parentValue =
    vecTreeFindWhere Forward tree (\index -> do
        value <- M.read (values tree) index
        return (value == parentValue))


vecTreefindFirstChildIndex :: (VecTree s String) -> Int -> ST s (Maybe Int)
vecTreefindFirstChildIndex tree targetParent =
    vecTreeFindWhere Forward tree (\index -> do
        p <- M.read (parent tree) index
        return (index /= targetParent && p == targetParent))


vecTreeFindLastChildIndex :: (VecTree s String) -> Int -> ST s (Maybe Int)
vecTreeFindLastChildIndex tree targetParent =
    vecTreeFindWhere Reverse tree (\index -> do
        p <- M.read (parent tree) index
        return (index /= targetParent && p == targetParent))


-- Вставить элемент в дерево (прикрепить новый узел к заданному узлу)
vecTreeAppendChild :: VecTree s String -> String -> String -> ST s (Maybe (VecTree s String))
vecTreeAppendChild tree target x = runMaybeT $ do
    parent_index <- MaybeT $ vecTreeFindNodeIndex tree target

    lift $ do
        last_child_index <- vecTreeFindLastChildIndex tree parent_index

        p <- M.grow (parent tree) 1
        l <- M.grow (left tree) 1
        v <- M.grow (values tree) 1

        let x_index = M.length $ values tree

        M.write p x_index parent_index
        M.write l x_index x_index
        M.write v x_index x

        case last_child_index of
            Nothing -> return ()
            Just lci -> M.write l x_index lci

        return $ VecTree p l v


snapshot :: VecTree s String -> ST s ([Int], [Int], [String])
snapshot tree = do
    ps <- V.freeze (parent tree)
    ls <- V.freeze (left tree)
    vs <- V.freeze (values tree)
    return (V.toList ps, V.toList ls, V.toList vs)


-- Пример запуска
vecTreeDemoExample :: IO ()
vecTreeDemoExample = do
    let result = runST $ runMaybeT $ do
            treeR <- lift (makeVecTree "R")

            -- tree1 <- MaybeT (insertVecTree treeR "R" "A")
            -- tree2 <- MaybeT (insertVecTree tree1 "R" "B")
            -- tree3 <- MaybeT (insertVecTree tree2 "R" "C")
            -- tree4 <- MaybeT (insertVecTree tree3 "R" "D")
            -- tree5 <- MaybeT (insertVecTree tree4 "R" "E")
            -- tree6 <- MaybeT (insertVecTree tree5 "R" "F")
            -- ([0,0,0,0,0,0,0],[0,1,1,2,3,4,5],["R","A","B","C","D","E","F"])

            -- tree1 <- MaybeT (insertVecTree treeR "R" "A")
            -- tree2 <- MaybeT (insertVecTree tree1 "R" "B")
            -- tree3 <- MaybeT (insertVecTree tree2 "B" "D")
            -- tree4 <- MaybeT (insertVecTree tree3 "R" "E")
            -- tree5 <- MaybeT (insertVecTree tree4 "R" "F")
            -- ([0,0,0,2,0,0],[0,1,1,3,2,4],["R","A","B","D","E","F"])

            tree1 <- MaybeT (vecTreeAppendChild treeR "R" "A")
            tree2 <- MaybeT (vecTreeAppendChild tree1 "R" "B")
            tree3 <- MaybeT (vecTreeAppendChild tree2 "B" "C")
            tree4 <- MaybeT (vecTreeAppendChild tree3 "B" "D")
            tree5 <- MaybeT (vecTreeAppendChild tree4 "A" "E")
            -- ([0,0,0,2,2,1],[0,1,1,3,3,5],["R","A","B","C","D","E"])

            lift (snapshot tree5)

    print result


-- ********************** простое дерево **********************


-- Тип для обычного дерева
data SimpleTree x = Tree x [SimpleTree x] deriving (Eq, Show)


-- Конструктор дерева, создает корневой узел
makeSimpleTree :: x -> SimpleTree x
makeSimpleTree x = Tree x []


-- Вставить элемент в дерево (прикрепить новый узел к заданному узлу)
simpleTreeAppendChild :: SimpleTree String -> String -> String -> Maybe (SimpleTree String)
simpleTreeAppendChild (Tree parentValue children) target x =
    if parentValue == target
        then Just $ Tree parentValue (children ++ [Tree x []])
        else Tree parentValue <$> updateFirst children
    where
        updateFirst [] = Nothing
        updateFirst (y:ys) =
            case simpleTreeAppendChild y target x of
                Just updatedChild -> Just (updatedChild : ys)
                Nothing -> (y:) <$> updateFirst ys


exampleSimpleTree :: SimpleTree String
exampleSimpleTree =
  Tree "R"
    [ Tree "A"
        [Tree "E" []]
    , Tree "B"
        [ Tree "C" []
        , Tree "D" []
        ]
    ]


-- ********* конвертация обычного дерева в векторное **********


simpleTreeToVecTree :: VecTree s String -> SimpleTree String -> ST s (Maybe (VecTree s String))
simpleTreeToVecTree tree (Tree parentValue children) =
    runMaybeT $ foldM (vecTreeAddSubtree parentValue) tree children


vecTreeAddSubtree :: String -> VecTree s String -> SimpleTree String -> MaybeT (ST s) (VecTree s String)
vecTreeAddSubtree parentValue currentTree child = do
    updated <- MaybeT $
        vecTreeAppendChild currentTree parentValue (simpleTreeGetChildKey child)
    MaybeT $ simpleTreeToVecTree updated child


simpleTreeGetChildKey :: SimpleTree String -> String
simpleTreeGetChildKey = (\(Tree c _) -> c)


simpleTreeToVectreeDemoExample :: IO ()
simpleTreeToVectreeDemoExample = do
    let result = runST $ runMaybeT $ do
            let source = exampleSimpleTree
                rootValue = simpleTreeGetChildKey source
            root <- lift $ makeVecTree rootValue
            tree <- MaybeT $ simpleTreeToVecTree root source
            lift $ snapshot tree
    print result


-- ********* конвертация векторного дерева в обычное **********


vecTreeToSimpleTree :: [Int] -> [String] -> Maybe (SimpleTree String)
vecTreeToSimpleTree parents values =
    case (parents, values) of
        (_:ps, v:vs) -> foldM appendNode (Tree v []) (zip3 [1 ..] ps vs)
        _ -> Nothing
  where
    appendNode tree (nodeIndex, parentIndex, value)
        | parentIndex < 0 || parentIndex >= nodeIndex = Nothing
        | otherwise = simpleTreeAppendChild tree (values !! parentIndex) value


-- ************************** тесты ***************************

roundTrip :: SimpleTree String -> Maybe (SimpleTree String)
roundTrip source = runST $ runMaybeT $ do
    root <- lift $ makeVecTree (simpleTreeGetChildKey source)
    vectorTree <- MaybeT $ simpleTreeToVecTree root source
    (parents, _, values) <- lift $ snapshot vectorTree
    MaybeT $ pure $ vecTreeToSimpleTree parents values


testRoundTrips :: Int -> SimpleTree String -> IO ()
testRoundTrips repetitions source = go 1 source
  where
    go iteration current
      | iteration > repetitions =
          putStrLn $
            "OK: " ++ show repetitions ++ " циклов конвертации"

      | otherwise =
          case roundTrip current of
            Nothing ->
              fail $
                "Конвертация вернула Nothing на цикле "
                  ++ show iteration

            Just restored
              | restored == source ->
                  go (iteration + 1) restored

              | otherwise ->
                  fail $
                    "Дерево изменилось на цикле "
                      ++ show iteration
                      ++ "\nОжидалось: " ++ show source
                      ++ "\nПолучено:  " ++ show restored


conversionTests :: IO ()
conversionTests = do
  putStrLn "Один корень:"
  testRoundTrips 100 (makeSimpleTree "R")

  putStrLn "Цепочка:"
  testRoundTrips 100 $
    Tree "R"
      [Tree "A"
        [Tree "B" []]]

  putStrLn "Несколько детей:"
  testRoundTrips 100 $
    Tree "R"
      [ Tree "A" []
      , Tree "B" []
      , Tree "C" []
      ]

  putStrLn "Ветвящееся дерево:"
  testRoundTrips 100 exampleSimpleTree
