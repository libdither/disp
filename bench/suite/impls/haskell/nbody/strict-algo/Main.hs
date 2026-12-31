{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newListArray, readArray, writeArray)
import Data.Char (isSpace)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Printf (printf)

nbodies :: Int
nbodies = 5

piVal, solarMass, daysPerYear :: Double
piVal = 3.141592653589793
solarMass = 4.0 * piVal * piVal
daysPerYear = 365.24

initData :: [Double]
initData =
  [ 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, solarMass
  , 4.84143144246472090e+00
  , -1.16032004402742839e+00
  , -1.03622044471123109e-01
  , 1.66007664274403694e-03 * daysPerYear
  , 7.69901118419740425e-03 * daysPerYear
  , -6.90460016972063023e-05 * daysPerYear
  , 9.54791938424326609e-04 * solarMass
  , 8.34336671824457987e+00
  , 4.12479856412430479e+00
  , -4.03523417114321381e-01
  , -2.76742510726862411e-03 * daysPerYear
  , 4.99852801234917238e-03 * daysPerYear
  , 2.30417297573763929e-05 * daysPerYear
  , 2.85885980666130812e-04 * solarMass
  , 1.28943695621391310e+01
  , -1.51111514016986312e+01
  , -2.23307578892655734e-01
  , 2.96460137564761618e-03 * daysPerYear
  , 2.37847173959480950e-03 * daysPerYear
  , -2.96589568540237556e-05 * daysPerYear
  , 4.36624404335156298e-05 * solarMass
  , 1.53796971148509165e+01
  , -2.59193146099879641e+01
  , 1.79258772950371181e-01
  , 2.68067772490389322e-03 * daysPerYear
  , 1.62824170038242295e-03 * daysPerYear
  , -9.51592254519715870e-05 * daysPerYear
  , 5.15138902046611451e-05 * solarMass
  ]

runNbody :: Int -> (Double, Double)
runNbody !steps = runST $ do
  arr <- newListArray (0, nbodies * 7 - 1) initData :: ST s (STUArray s Int Double)

  let offsetMomentum !i !px !py !pz
        | i == nbodies = do
            writeArray arr 3 (-px / solarMass)
            writeArray arr 4 (-py / solarMass)
            writeArray arr 5 (-pz / solarMass)
        | otherwise = do
            let !base = i * 7
            vx <- readArray arr (base + 3)
            vy <- readArray arr (base + 4)
            vz <- readArray arr (base + 5)
            m  <- readArray arr (base + 6)
            offsetMomentum (i + 1) (px + vx * m) (py + vy * m) (pz + vz * m)

      energyInner !i !xi !yi !zi !mi !j !e
        | j == nbodies = pure e
        | otherwise = do
            let !bj = j * 7
            xj <- readArray arr bj
            yj <- readArray arr (bj + 1)
            zj <- readArray arr (bj + 2)
            mj <- readArray arr (bj + 6)
            let !dx = xi - xj
                !dy = yi - yj
                !dz = zi - zj
                !dist = sqrt (dx * dx + dy * dy + dz * dz)
            energyInner i xi yi zi mi (j + 1) (e - (mi * mj) / dist)

      energyOuter !i !e
        | i == nbodies = pure e
        | otherwise = do
            let !bi = i * 7
            xi  <- readArray arr bi
            yi  <- readArray arr (bi + 1)
            zi  <- readArray arr (bi + 2)
            vxi <- readArray arr (bi + 3)
            vyi <- readArray arr (bi + 4)
            vzi <- readArray arr (bi + 5)
            mi  <- readArray arr (bi + 6)
            let !e1 = e + 0.5 * mi * (vxi * vxi + vyi * vyi + vzi * vzi)
            e2 <- energyInner i xi yi zi mi (i + 1) e1
            energyOuter (i + 1) e2

      advancePairsInner !dt !bi !xi !yi !zi !mi !j
        | j == nbodies = pure ()
        | otherwise = do
            let !bj = j * 7
            xj  <- readArray arr bj
            yj  <- readArray arr (bj + 1)
            zj  <- readArray arr (bj + 2)
            mj  <- readArray arr (bj + 6)
            let !dx = xi - xj
                !dy = yi - yj
                !dz = zi - zj
                !d2 = dx * dx + dy * dy + dz * dz
                !mag = dt / (d2 * sqrt d2)
            vxi <- readArray arr (bi + 3)
            vyi <- readArray arr (bi + 4)
            vzi <- readArray arr (bi + 5)
            writeArray arr (bi + 3) (vxi - (dx * mj) * mag)
            writeArray arr (bi + 4) (vyi - (dy * mj) * mag)
            writeArray arr (bi + 5) (vzi - (dz * mj) * mag)
            vxj <- readArray arr (bj + 3)
            vyj <- readArray arr (bj + 4)
            vzj <- readArray arr (bj + 5)
            writeArray arr (bj + 3) (vxj + (dx * mi) * mag)
            writeArray arr (bj + 4) (vyj + (dy * mi) * mag)
            writeArray arr (bj + 5) (vzj + (dz * mi) * mag)
            advancePairsInner dt bi xi yi zi mi (j + 1)

      advancePairsOuter !dt !i
        | i == nbodies = pure ()
        | otherwise = do
            let !bi = i * 7
            xi <- readArray arr bi
            yi <- readArray arr (bi + 1)
            zi <- readArray arr (bi + 2)
            mi <- readArray arr (bi + 6)
            advancePairsInner dt bi xi yi zi mi (i + 1)
            advancePairsOuter dt (i + 1)

      advancePos !dt !i
        | i == nbodies = pure ()
        | otherwise = do
            let !bi = i * 7
            x  <- readArray arr bi
            y  <- readArray arr (bi + 1)
            z  <- readArray arr (bi + 2)
            vx <- readArray arr (bi + 3)
            vy <- readArray arr (bi + 4)
            vz <- readArray arr (bi + 5)
            writeArray arr bi       (x + dt * vx)
            writeArray arr (bi + 1) (y + dt * vy)
            writeArray arr (bi + 2) (z + dt * vz)
            advancePos dt (i + 1)

      loop 0 = pure ()
      loop !k = do
        advancePairsOuter 0.01 0
        advancePos 0.01 0
        loop (k - 1)

  offsetMomentum 0 0.0 0.0 0.0
  !e0 <- energyOuter 0 0.0
  loop steps
  !e1 <- energyOuter 0 0.0
  pure (e0, e1)

-- Format finite IEEE-754 Double using exact binary64 round-half-to-even (matching Python %.9f).
fmtFixed9 :: Double -> String
fmtFixed9 !x =
  let neg = x < 0 || isNegativeZero x
      scaled :: Integer
      scaled = round (abs (toRational x) * 1000000000)
      (ip, fp) = scaled `quotRem` 1000000000
      sign = if neg then "-" else ""
  in printf "%s%d.%09d" sign ip fp

main :: IO ()
main = do
  args <- getArgs
  let !n = case args of
        (s:_) -> case dropWhile isSpace s of
          "" -> 1000
          t  -> read t :: Int
        [] -> 1000
  if n < 0
    then exitFailure
    else do
      let (!e0, !e1) = runNbody n
      putStrLn (fmtFixed9 e0)
      putStrLn (fmtFixed9 e1)
