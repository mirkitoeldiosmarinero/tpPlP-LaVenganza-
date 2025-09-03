-- | Un `Histograma` es una estructura de datos que permite contar cuántos valores hay en cada rango.
-- @vacio n (a, b)@ devuelve un histograma vacío con n+2 casilleros:
--
-- * @(-inf, a)@
-- * @[a, a + tamIntervalo)@
-- * @[a + tamIntervalo, a + 2*tamIntervalo)@
-- * ...
-- * @[b - tamIntervalo, b)@
-- * @[b, +inf)@
--
-- `vacio`, `agregar` e `histograma` se usan para construir un histograma.
module Histograma
  ( Histograma, -- No se exportan los constructores
    vacio,
    agregar,
    histograma,
    Casillero (..),
    casMinimo,
    casMaximo,
    casCantidad,
    casPorcentaje,
    casilleros,
  )
where
import Data.List (zipWith4)
import Util

data Histograma = Histograma Float Float [Int]   deriving (Show, Eq)

-- | Inicializa un histograma vacío con @n@ casilleros para representar
-- valores en el rango y 2 casilleros adicionales para los valores fuera del rango.
-- Require que @l < u@ y @n >= 1@.

recr :: (a -> [a] -> b -> b) -> b -> [a] -> b
recr _ z [] = z
recr f z (x : xs) = f x xs (recr f z xs)
--------------------------------------------





----------------------------------------------3)
listaAgregaCeros::Int->[Int]
listaAgregaCeros n= [0 | x <- [1..n]]

vacio :: Int -> (Float, Float) -> Histograma
vacio n (l, u) = Histograma l ((u-l)/(fromIntegral n)) (listaAgregaCeros (n+2))

----------------------------------------------4)
-- | Agrega un valor al histograma.
agregar' :: Float -> Histograma -> [Int]
agregar' x (Histograma prim seg list)=(recr (\a listC rec-> \y-> if x<(prim+y)||null listC then (a+1):listC else a:rec (y+seg) ) (const[]) list)  0

agregar :: Float -> Histograma -> Histograma 
agregar x (Histograma prim seg list)=Histograma prim seg (agregar' x (Histograma prim seg list))

----------------------------------------------5)

-- | Arma un histograma a partir de una lista de números reales con la cantidad de casilleros y rango indicados.
histograma' :: Int -> (Float, Float) -> [Float] -> [Int]
histograma' n (a,b) xs = (recr (\x cola rec-> \ y -> if (null cola) then (agregar' x y) else rec (Histograma a ((b-a)/(fromIntegral n)) (agregar' x y))  ) (const[]) xs ) (vacio n (a,b))

histograma :: Int -> (Float, Float) -> [Float] -> Histograma
histograma n (a,b) xs =Histograma a ((b-a)/(fromIntegral n)) (histograma' n (a,b) xs )



----------------------------------------------6)

-- | Un `Casillero` representa un casillero del histograma con sus límites, cantidad y porcentaje.
-- Invariante: Sea @Casillero m1 m2 c p@ entonces @m1 < m2@, @c >= 0@, @0 <= p <= 100@
data Casillero = Casillero Float Float Int Float
  deriving (Show, Eq)

-- | Mínimo valor del casillero (el límite inferior puede ser @-inf@)
casMinimo :: Casillero -> Float
casMinimo (Casillero m _ _ _) = m

-- | Máximo valor del casillero (el límite superior puede ser @+inf@)
casMaximo :: Casillero -> Float
casMaximo (Casillero _ m _ _) = m

-- | Cantidad de valores en el casillero. Es un entero @>= 0@.
casCantidad :: Casillero -> Int
casCantidad (Casillero _ _ c _) = c

-- | Porcentaje de valores en el casillero respecto al total de valores en el histograma. Va de 0 a 100.
casPorcentaje :: Casillero -> Float
casPorcentaje (Casillero _ _ _ p) = p

-- | Dado un histograma, devuelve la lista de casilleros con sus límites, cantidad y porcentaje.

casilleros :: Histograma -> [Casillero]
casilleros a =   zipWith4 (\a b c d ->(Casillero a b c d) ) (casillerosMin a) (casillerosMax a) (casilleroscant a) (casillerosPorcentaje a)


casillerosMin::Histograma->[Float]
casillerosMin (Histograma ini10 fin5 lis)=(foldr(\x rec-> \y j-> if j==0 then -1/0:rec ini10 3 else y:rec(y+fin5) 3)  (\a b->[]) lis)  0 0

casillerosMax::Histograma->[Float]
casillerosMax (Histograma ini10 fin5 lis)=(recr(\x lista rec-> \y-> if null lista then 1/0:[] else y:rec(y+fin5))  (\a->[]) lis)  ini10

casilleroscant::Histograma->[Int]
casilleroscant (Histograma ini10 fin5 lis)= lis

sumaFod::[Int]->Int
sumaFod l= foldr (+) 0 l

casillerosPorcentaje::Histograma->[Float]
casillerosPorcentaje (Histograma ini10 fin5 lis)=foldr (\a rec -> \y-> if a==0 then (0:rec y) else ((a/y)*100):rec y ) (\a->[]) (map fromIntegral lis) (fromIntegral (sumaFod lis))

--data Histograma = Histograma Float Float [Int]   deriving (Show, Eq)

--zipWith agarra 2 lista y una funcion y las ejecuta: "ghci> zipWith (+) [1, 2, 3] [10, 20, 30]"->[11, 22, 33]
--zipWith3 es lo mismo pero toma 3 listas;
--zipWith4 es lo mismo pero toma 4 listas; 


