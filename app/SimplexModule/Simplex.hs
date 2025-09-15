module SimplexModule.Simplex (
    transformRequisites,
    splitBN
) where

import Algebra

transformRequisites :: (Num n) => Matrix n -> Matrix n
transformRequisites matrix = 
    let num_new_params = length matrix
        num_old_params = length (matrix!!1)
        rows = [0..num_new_params-1]
        columns = [0..num_new_params+num_old_params-1]
    in
    [
        [
            if col_n < num_old_params then
                matrix!!row_n!!col_n
            else if col_n == num_old_params + row_n then
                1
            else
                0
            | col_n <- columns
        ]
        | row_n <- rows
    ]

splitBN :: (Num n) => (Integral i) => Matrix n -> [i] -> (Matrix n, Matrix n)
splitBN matrix selected =
    let b = [
                [
                    value
                    | (col_n, value) <- zip [0..] line,
                    elem col_n selected
                ] 
                | line <- matrix
            ]
        n = [
                [
                    value
                    | (col_n, value) <- zip [0..] line,
                    not (elem col_n selected)
                ] 
                | line <- matrix
            ]
    in
    (b, n)
