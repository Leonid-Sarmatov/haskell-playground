module MonadTwoBanksTask where

import Control.Monad.State.Strict
import Control.Monad.Except

import qualified Data.Map.Strict as Map

-- ************* банковские транзакции на словарях ************

-- Некое имя аккаунта
type Account = String

-- Имитация базы данных на словаре (реестр)
type Ledger = Map.Map Account Integer

data BankError
    = UnknownAccount Account
    | InsufficientFunds Account
    | InvalidAmount
    deriving (Eq, Show)

type BankA a = StateT Ledger (Either BankError) a
type BankB a = ExceptT BankError (State Ledger) a

-- Для банка A

updateBalance_BankA :: Account -> (Integer -> Either BankError Integer) -> BankA ()
updateBalance_BankA acc action = do
    ledger <- get
    case (Map.lookup acc ledger) of 
        Nothing -> do
            lift $ Left $ UnknownAccount acc
        Just c -> do
            case action c of 
                Left e -> lift $ Left e
                Right v -> do
                    put $ Map.insert acc v ledger


-- Начислить деньги
credit_BankA :: Account -> Integer -> BankA ()
credit_BankA account value = do
    updateBalance_BankA account credit_handler
    where
        credit_handler current
            | value <= 0 = Left $ InvalidAmount
            | otherwise = Right (current + value)


-- Списать деньги
debit_BankA :: Account -> Integer -> BankA ()
debit_BankA account value = do
    updateBalance_BankA account debit_handler
    where
        debit_handler current
            | value <= 0 = Left $ InvalidAmount
            | current - value < 0 = Left $ InsufficientFunds account
            | otherwise = Right (current - value)


-- Перевести со счёта на счёт
transfer_BankA :: Account -> Account -> Integer -> BankA ()
transfer_BankA a_src a_dst value = do
    debit_BankA a_src value
    credit_BankA a_dst value
    

-- Для банка B

updateBalance_BankB :: Account -> (Integer -> ExceptT BankError (State Ledger) Integer) -> BankB ()
updateBalance_BankB account action = do
    ledger <- get
    case (Map.lookup account ledger) of 
        Nothing -> do
            throwError $ UnknownAccount account
        Just c -> do
            res <- action c
            put $ Map.insert account res ledger


-- Начислить деньги
credit_BankB :: Account -> Integer -> BankB ()
credit_BankB account value = do
    updateBalance_BankB account credit_handler
    where
        credit_handler current
            | value <= 0 = throwError InvalidAmount
            | otherwise = return (current + value)


-- Списать деньги
debit_BankB :: Account -> Integer -> BankB ()
debit_BankB account value = do
    updateBalance_BankB account debit_handler
    where
        debit_handler current
            | value <= 0 = throwError InvalidAmount
            | current - value < 0 = throwError $ InsufficientFunds account
            | otherwise = return (current - value)


transfer_BankB :: Account -> Account -> Integer -> BankB ()
transfer_BankB a_src a_dst value = do
    debit_BankB a_src value
    credit_BankB a_dst value


-- ********* банковские транзакции на словарях (тесты) ********

bankADemoExample :: IO ()
bankADemoExample = do
    mapM_ check tests
    putStrLn "Все тесты пройдены."
  where
    ledger :: Integer -> Integer -> Ledger
    ledger alice bob = Map.fromList
        [ ("alice", alice)
        , ("bob", bob)
        ]

    initial :: Ledger
    initial = ledger 100 20

    tests :: [(String, BankA (), Either BankError ((), Ledger))]
    tests =
        [ ( "Начисление"
          , credit_BankA "alice" 30
          , Right ((), ledger 130 20)
          )

        , ( "Списание"
          , debit_BankA "alice" 30
          , Right ((), ledger 70 20)
          )

        , ( "Перевод"
          , transfer_BankA "alice" "bob" 30
          , Right ((), ledger 70 50)
          )

        , ( "Списание всего баланса"
          , debit_BankA "alice" 100
          , Right ((), ledger 0 20)
          )

        , ( "Недостаточно средств"
          , debit_BankA "bob" 21
          , Left (InsufficientFunds "bob")
          )

        , ( "Начисление на неизвестный счёт"
          , credit_BankA "ghost" 30
          , Left (UnknownAccount "ghost")
          )

        , ( "Списание с неизвестного счёта"
          , debit_BankA "ghost" 30
          , Left (UnknownAccount "ghost")
          )

        , ( "Перевод неизвестному получателю"
          , transfer_BankA "alice" "ghost" 30
          , Left (UnknownAccount "ghost")
          )

        , ( "Перевод от неизвестного отправителя"
          , transfer_BankA "ghost" "bob" 30
          , Left (UnknownAccount "ghost")
          )

        , ( "Начисление нуля"
          , credit_BankA "alice" 0
          , Left InvalidAmount
          )

        , ( "Начисление отрицательной суммы"
          , credit_BankA "alice" (-10)
          , Left InvalidAmount
          )

        , ( "Списание нуля"
          , debit_BankA "alice" 0
          , Left InvalidAmount
          )

        , ( "Списание отрицательной суммы"
          , debit_BankA "alice" (-10)
          , Left InvalidAmount
          )

        , ( "Перевод при недостатке средств"
          , transfer_BankA "bob" "alice" 30
          , Left (InsufficientFunds "bob")
          )

        , ( "Перевод самому себе"
          , transfer_BankA "alice" "alice" 30
          , Right ((), initial)
          )

        , ( "Последовательность переводов"
          , do
                transfer_BankA "alice" "bob" 30
                transfer_BankA "bob" "alice" 10
          , Right ((), ledger 80 40)
          )
        ]

    check (name, action, expected) = do
        let actual = runStateT action initial
        if actual == expected
            then putStrLn ("OK: " ++ name) >> putStrLn ("result: " ++ show actual)
            else fail $
                "FAIL: " ++ name
                ++ "\n  Ожидалось: " ++ show expected
                ++ "\n  Получено:  " ++ show actual