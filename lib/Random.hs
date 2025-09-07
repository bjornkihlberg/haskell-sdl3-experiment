module Random (
  Seed,
  lcg,
) where

type Seed = Int

-- https://statmath.wu.ac.at/software/src/prng-3.0.2/doc/prng.html/Table_LCG.html
lcg :: Seed -> Int
lcg seed = mod (950706376 * seed) 2147483647
