module Algebra (
    showMatrix,
    solveLinear,
    invertMatrix,
    Matrix
) where

type Matrix n = [[n]]

showMatrix :: (Show n) => Matrix n -> String
showMatrix = foldr (\line acc -> show line ++ "\n" ++ acc) ""

-- TODO
solveLinear :: (Num n) => Matrix n -> [n] -> [n]
solveLinear _ values = [0 | _ <- values]

invertMatrix :: (Fractional n) => Matrix n -> Either String (Matrix n)
invertMatrix [[a, b], [c, d]] =
    let factor = a*d - b*c in
    Right [[d/factor, -b/factor], [-c/factor, a/factor]]
invertMatrix _ = Left "Não deu"
