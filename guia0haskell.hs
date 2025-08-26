factoreal::Int->Int
factoreal 0 = 1
factoreal x = x * factoreal (x-1)
----
valorABS::Int->Int
valorABS = \x-> if x>0 then x else -x 
-----------------------------
anobicesto::Int->Bool
anobicesto x = (mod x 4 == 0) && (if (mod x 100 == 0) then (mod x 400 == 0) else True )
 --Con guarda
anobicestoo :: Int -> Bool
anobicestoo x
    | mod x 400 == 0 = True
    | mod x 100 == 0 = False
    | mod x 4   == 0 = True
    | otherwise      = False
-----------------------------
{-
Ejercicio 3
Contamos con los tipos Maybe y Either definidos como sigue:
data Maybe a = Nothing | Just a
data Either a b = Left a | Right b
-}
inversomulti::Float->Maybe Float
inversomulti x
    |x == 0 = Nothing
    |otherwise = Just (1 / x)
 --inversomulti 0=Nothing
 --inversomulti x=Just(1/x)

aentero:: Either Int Bool->Int
aentero (Right True) = 1
aentero (Right False) = 0
aentero (Left x) = x
--------
sacar::Eq a=>a->[a]->[a]
sacar _ [] = []
sacar e (y:xs) 
    | e == y    = sacar e xs
    | otherwise = y : sacar e xs

--
limpiar::String->String->String
limpiar [] y = y
limpiar (x:xs) y = limpiar xs (sacar x y)
--

--difPromedio::[Float]->[Float]
--difPromedio X= promedio (sumatos X) X

-------------------------------------------------------------------------------------------
data Direccion = Norte | Este | Sur | Oeste deriving (Eq, Show) ---ponele que importante
direcOP::Direccion->Direccion
direcOP x
    |x == Norte =Sur
    |x == Sur = Norte 
    |x == Este =Oeste
    |otherwise=Este
---
-------------------------------------------------------------------------------------------
data AB a = Nil | Bin (AB a) a (AB a) deriving (Eq, Show)
producto::AB Int->Int
producto Nil = 1
producto (Bin i v d)= v* (producto i) * (producto d)

inorder::AB Int->[Int]
inorder Nil = []
inorder (Bin i v d)=inorder i ++ [v] ++ inorder d


posorden :: AB a -> [a]
posorden Nil = []
posorden (Bin i v d) = [v]++posorden i ++ posorden d


postorder :: AB a -> [a]
postorder Nil = []
postorder (Bin i v d) =  postorder i ++ postorder d ++ [v]


-------------------------------------------------------------------------------------------
{-Implementemos un conjunto con la siguiente interfaz:
vacio :: Conj a
insertar :: Eq a => a -> Conj a -> Conj a
pertenece :: Eq a => a -> Conj a -> Bool
eliminar :: Eq a => a -> Conj a -> Conj a
Elegimos la siguiente estructura de representacion:-}
data Conj a = CConj [a] deriving Show
vacio :: Conj a
vacio =CConj[]

insertar :: Eq a => a -> Conj a -> Conj a
insertar x (CConj i)= if pertenece x (CConj i) then (CConj i) else (CConj (x:i))

pertenece :: Eq a => a -> Conj a -> Bool
pertenece v (CConj []) = False
pertenece v (CConj (x:xs) )= if v==x then True else  pertenece v (CConj xs) 

eliminar :: Eq a => a -> Conj a -> Conj a
eliminar v (CConj [])=(CConj [])
eliminar v (CConj (x:xs))
    |v==x =(CConj xs)
    |otherwise = insertar x (eliminar v (CConj xs))
-------------------------------------------------------------------------------------------
{-Implementemos un diccionario con la siguiente interfaz:
vacioD :: Dict k v
definir :: Ord k => k -> v -> Dict k v -> Dict k v
buscar :: Ord k => k -> Dict k v -> Maybe v
Elegimos la siguiente estructura de representacion:
data Dict k v = CDict (AB (k, v))
con el siguiente invariante:
▶ El arbol binario debe ser un arbol binario de busqueda.
Es decir, en cada subarbol:
▶ Las claves del subarbol izquierdo son menores que la raiz.
▶ Las claves del subarbol derecho son mayores que la raiz.-}

data Dict k v = CDict (AB (k, v))  deriving (Show) -- data AB a = Nil | Bin (AB a) a (AB a) ---el arbol este es un arbol de busqueda(me la hacen mas facil(no lo tengo que implementar)) 

vacioD :: Dict k v
vacioD = CDict Nil

insertarenelABB:: Ord k => k -> v -> AB (k, v) -> AB (k, v)
insertarenelABB k v Nil=Bin(Nil,(k,v),Nil)
insertarenelABB k v (Bin i (K,V) d)
                |k>K = (Bin i (K,V) (insertarenelABB k v d))
                |k<K = (Bin (insertarenelABB k v i) (K,V) d)

definir :: Ord k => k -> v -> Dict k v -> Dict k v
definir k v (CDict arb)= CDict(insertarenelABB k v arb)
---este de buscar lo hizo gpt(me daba paja)
buscarEnAB :: Ord k => k -> AB (k, v) -> Maybe v
buscarEnAB _ Nil = Nothing -- Caso base: Si el árbol es vacío, la clave no está.
buscarEnAB claveBuscada (Bin izq (clave, valor) der)
    | claveBuscada < clave = buscarEnAB claveBuscada izq -- La clave buscada es menor, vamos a la izquierda.
    | claveBuscada > clave = buscarEnAB claveBuscada der -- La clave buscada es mayor, vamos a la derecha.
    | otherwise            = Just valor -- ¡Encontramos la clave! Devolvemos el valor envuelto en 'Just'.

-- 'buscar' desenvuelve el árbol y llama a la función auxiliar.
buscar :: Ord k => k -> Dict k v -> Maybe v
buscar k (CDict arbol) = buscarEnAB k arbol


-------------------------------------------------------------------------------------------

{-
Definir una funci´on: subsecuencias :: [a] -> [[a]] que dada
una lista, devuelva la lista de todas sus posibles subsecuencias.
Por ejemplo, las subsecuencias de [1, 2, 3] son:
[[], [1], [2], [3], [1, 2], [1, 3], [2, 3], [1, 2, 3]]
-}
subsecuencias::[a]->[[a]] ---------fulll dificil
subsecuencias []=[[]]
subsecuencias (x:xs)=subsecuencias xs ++  map (x:) (subsecuencias xs)
------------------------------------------------------------------------------
{-Definir una funci´on: permutaciones :: [a] -> [[a]] que dada
una lista, devuelva la lista de todas sus posibles permutaciones.
Por ejemplo, las permutaciones de [1, 2, 3] son:
[[1, 2, 3], [1, 3, 2], [2, 1, 3]
[2, 3, 1], [3, 1, 2], [3, 2, 1]]-}

-- Función principal para calcular permutaciones
permutaciones :: [a] -> [[a]]
permutaciones [] = [[]] -- Caso base: La única permutación de una lista vacía es ella misma.
permutaciones (x:xs) = concatMap (intercalar x) (permutaciones xs)

-- Función auxiliar que inserta un elemento en todas las posiciones posibles de una lista.
-- Ej: intercalar 1 [2,3] -> [[1,2,3], [2,1,3], [2,3,1]]
intercalar :: a -> [a] -> [[a]]
intercalar x [] = [[x]]
intercalar x (y:ys) = (x:y:ys) : map (y:) (intercalar x ys)