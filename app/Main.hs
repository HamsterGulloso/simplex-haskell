module Main where

import SimplexModule.Simplex (splitBN, transformRequisites)
import Algebra (showMatrix, solveLinear, invertMatrix)

main :: IO ()
main = do
    let ativacao = [1, 2]
        restricoes = [[2, 1], [1, 1], [4, 7]]
        limites = [6, 4]
        x_escolhidos = [0, 2]
        a = transformRequisites restricoes
        (b, n) = splitBN a x_escolhidos
        b' = invertMatrix b
        sol = solveLinear b limites
    putStrLn "X escolhidos:"
    print (map (1 +) x_escolhidos)
    putStrLn "Matriz A:"
    putStrLn (showMatrix a)
    putStrLn "Matriz B:"
    putStrLn (showMatrix b)
    putStrLn "Matriz N:"
    putStrLn (showMatrix n)
    putStrLn "Matriz B-1:"
    case b' of
        Right m -> putStrLn (showMatrix m)
        Left e -> putStrLn e
    putStrLn "Solução para B:"
    print sol
