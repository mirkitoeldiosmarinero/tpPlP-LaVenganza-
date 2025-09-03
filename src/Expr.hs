module Expr
  ( Expr (..),
    recrExpr,
    foldExpr,
    eval,
    armarHistograma,
    evalHistograma,
    mostrar,
  )
where
 
import Generador
import Histograma

-- | Expresiones aritméticas con rangos ///Las expresiones de incierticalc se representan con el siguiente tipo algebraico
data Expr  = Const Float  | Rango Float Float  | Suma Expr Expr  | Resta Expr Expr  | Mult Expr Expr  | Div Expr Expr
  deriving (Show, Eq)


-------------------------------------------------------------------------------------------------7)

{-
A continuacion algunos ejemplos de expresiones:
   1 + 2 ×3 representa como Suma (Const 1.0) (Mult (Const 2.0) (Const 3.0)).
  (1 + 2) ×3 representa como Mult (Suma (Const 1.0) (Const 2.0)) (Const 3.0).
-}

{-
Definir las funciones recrExpr y foldExpr que corresponden con los esquemas de recursion
primitiva y estructural respectivamente del tipo Expr. Indicar el tipo de las funciones junto a sus definiciones.
Se permite usar recursion explicita en estas funciones.
-}
--data Expr  = Const Float  | Rango Float Float  | Suma Expr Expr  | Resta Expr Expr  | Mult Expr Expr  | Div Expr Expr

--            const               rango               suma      resta       multi     div
foldExpr :: (Float->Float)-> (Float->Float->Float)->(b->b->b)->(b->b->b)->(b->b->b)->(b->b->b)->Expr->b
foldExpr cons ran sum rest multi div (Const x)=cons x --este seria la id -- id x->x
foldExpr cons ran sum rest multi div (Rango x y)=ran x y
foldExpr cons ran sum rest multi div (Suma x y)= (foldExpr cons ran sum rest multi div x)+(foldExpr cons ran sum rest multi div x)
foldExpr cons ran sum rest multi div (Resta x y)= (foldExpr cons ran sum rest multi div x)-(foldExpr cons ran sum rest multi div x)
foldExpr cons ran sum rest multi div (Mult x y)= (foldExpr cons ran sum rest multi div x)*(foldExpr cons ran sum rest multi div x)
foldExpr cons ran sum rest multi div (Div x y)= (foldExpr cons ran sum rest multi div x)/(foldExpr cons ran sum rest multi div x)
--otra forma para que no sea mucho texto/codigo/quede mas "lindo" es con el were
{-
foldExpr :: (Float -> b) -> (Float -> Float -> b) -> (b -> b -> b) -> (b -> b -> b) -> (b -> b -> b) -> (b -> b -> b) -> Expr -> b
foldExpr cons ran sum rest multi div = corto
  where
    corto (Const x)   = cons x
    corto (Rango x y) = ran x y
    corto (Suma x y)  = sum (corto x) (corto y)
    corto (Resta x y) = rest (corto x) (corto y)
    corto (Mult x y)  = multi (corto x) (corto y)
    corto (Div x y)   = div (corto x) (corto y)
-}

recrExpr ::(Float->Float)-> (Float->Float->Float)->(b->Expr->b->Expr->b)->(b->Expr->b->Expr->b)->(b->Expr->b->Expr->b)->(b->Expr->b->Expr->b)->Expr->b
recrExpr cons ran sum rest multi div = corto
  where
    corto (Const x)   = cons x
    corto (Rango x y) = ran x y
    corto (Suma x y)  = sum (corto x) x (corto y) y
    corto (Resta x y) = rest (corto x) x (corto y) y
    corto (Mult x y)  = multi (corto x) x (corto y) y
    corto (Div x y)   = div (corto x) x (corto y) y


-------------------------------------------------------------------------------------------------8)
{-
Definir la funcion eval que permite obtener una posible evaluacion de una expresion dado
un generador de numeros aleatorios. No se permite recursion explicita.
El tipo deseado es eval :: Expr → Gen → (Float, Gen) para poder obtener el generador
resultante despues de generar algunos n ́umeros aleatorios para evaluar los rangos. Puede escribirse
usando G a como eval :: Expr → G Float.
Se debe usar dameUno para determinar el valor de un rango
-}

-- |eval:: Expr → Gen → (Float, Gen) -- |eval :: Expr -> G Float
-- |eval ex gen = foldExpr
--yo pense que era mas facil verlo asi como esta arriba peroooo sigo abajo 


-- estos dos son del mismo tipo: "eval :: Expr → Gen → (Float, Gen)" y "eval :: Expr → G Float.".  G a es un sinónimo de Gen -> (a, Gen)

--"dameUno :: (Float, Float) -> Gen → (Float, Gen)"
{-
Qué es dameUno?
Es la función más importante del módulo Generador. Usando la analogía del mazo de cartas:
dameUno es la acción de "sacar una carta" del mazo.
Le das un rango (ej: de 1 a 5) y un mazo (Gen), y te devuelve dos cosas:

    Un número que sacó de ese rango (la carta).

    El mazo actualizado sin esa carta, listo para la siguiente jugada.
-}
--sigue aca abajo










{-
foldExpr :: (Float -> b) -> (Float -> Float -> b) -> (b -> b -> b) -> (b -> b -> b) -> (b -> b -> b) -> (b -> b -> b) -> Expr -> b
foldExpr cons ran sum rest multi div = corto
  where
    corto (Const x)   = cons x
    corto (Rango x y) = ran x y
    corto (Suma x y)  = sum (corto x) (corto y)
    corto (Resta x y) = rest (corto x) (corto y)
    corto (Mult x y)  = multi (corto x) (corto y)
    corto (Div x y)   = div (corto x) (corto y)

-}
---  Gen → (Float, Gen)
--dameUno :: (Float, Float) -> G Float
tupla1::(a,b)->a
tupla1 (x,y)=x

tupla2::(a,b)->b
tupla2 (x,y)=y

eval :: Expr -> G Float 
eval ev g=(foldExpr (\a->\y->(a,y)) {-|-} (\a b->\y->dameUno(a,b) y) {-|-} (\a b-> \ y -> (((tupla1 a y)  + (tupla1 b (tupla2 a y))),(tupla2 b (tupla2 a y))) ) {-|-}  (\a b-> \ y -> (((tupla1 a y)  - (tupla1 b (tupla2 a y))),(tupla2 b (tupla2 a y))) ) {-|-} (\a b-> \ y -> (((tupla1 a y)  * (tupla1 b (tupla2 a y))),(tupla2 b (tupla2 a y))) ) {-|-} (\a b-> \ y -> (((tupla1 a y)  / (tupla1 b (tupla2 a y))),(tupla2 b (tupla2 a y))) ) {--} ev) g


--(((tupla1 a y)  + (tupla1 b (tupla2 a y))),(tupla2 b (tupla2 a y))) )

























-------------------------------------------------------------------------------------------------9)

-- | @armarHistograma m n f g@ arma un histograma con @m@ casilleros
-- a partir del resultado de tomar @n@ muestras de @f@ usando el generador @g@.
armarHistograma :: Int -> Int -> G Float -> G Histograma
armarHistograma m n f g = error "COMPLETAR EJERCICIO 9"

-- | @evalHistograma m n e g@ evalúa la expresión @e@ usando el generador @g@ @n@ veces
-- devuelve un histograma con @m@ casilleros y rango calculado con @rango95@ para abarcar el 95% de confianza de los valores.
-- @n@ debe ser mayor que 0.
evalHistograma :: Int -> Int -> Expr -> G Histograma
evalHistograma m n expr = error "COMPLETAR EJERCICIO 10"

-- Podemos armar histogramas que muestren las n evaluaciones en m casilleros.
-- >>> evalHistograma 11 10 (Suma (Rango 1 5) (Rango 100 105)) (genNormalConSemilla 0)
-- (Histograma 102.005486 0.6733038 [1,0,0,0,1,3,1,2,0,0,1,1,0],<Gen>)

-- >>> evalHistograma 11 10000 (Suma (Rango 1 5) (Rango 100 105)) (genNormalConSemilla 0)
-- (Histograma 102.273895 0.5878462 [239,288,522,810,1110,1389,1394,1295,1076,793,520,310,254],<Gen>)

-- | Mostrar las expresiones, pero evitando algunos paréntesis innecesarios.
-- En particular queremos evitar paréntesis en sumas y productos anidados.
mostrar :: Expr -> String
mostrar = error "COMPLETAR EJERCICIO 11"

data ConstructorExpr = CEConst | CERango | CESuma | CEResta | CEMult | CEDiv
  deriving (Show, Eq)

-- | Indica qué constructor fue usado para crear la expresión.
constructor :: Expr -> ConstructorExpr
constructor (Const _) = CEConst
constructor (Rango _ _) = CERango
constructor (Suma _ _) = CESuma
constructor (Resta _ _) = CEResta
constructor (Mult _ _) = CEMult
constructor (Div _ _) = CEDiv

-- | Agrega paréntesis antes y después del string si el Bool es True.
maybeParen :: Bool -> String -> String
maybeParen True s = "(" ++ s ++ ")"
maybeParen False s = s
