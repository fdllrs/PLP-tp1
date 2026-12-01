{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use fromMaybe" #-}
module Proceso (Procesador, AT (Nil, Tern), RoseTree (Rose), Trie (TrieNodo), foldAT, foldRose, foldTrie, procVacio, procId, procCola, procHijosRose, procHijosAT, procRaizTrie, procSubTries, unoxuno, sufijos, inorder, preorder, postorder, preorderRose, hojasRose, ramasRose, caminos, palabras, ifProc, (++!), (.!)) where

import Test.HUnit

-- Definiciones de tipos

type Procesador a b = a -> [b]

-- Árboles ternarios
data AT a = Nil | Tern a (AT a) (AT a) (AT a) deriving (Eq)

-- E.g., at = Tern 1 (Tern 2 Nil Nil Nil) (Tern 3 Nil Nil Nil) (Tern 4 Nil Nil Nil)
-- Es es árbol ternario con 1 en la raíz, y con sus tres hijos 2, 3 y 4.

-- RoseTrees
data RoseTree a = Rose a [RoseTree a] deriving (Eq)

-- E.g., rt = Rose 1 [Rose 2 [], Rose 3 [], Rose 4 [], Rose 5 []]
-- es el RoseTree con 1 en la raíz y 4 hijos (2, 3, 4 y 5)

-- Tries
data Trie a = TrieNodo (Maybe a) [(Char, Trie a)] deriving (Eq)

-- E.g., t = TrieNodo (Just True) [('a', TrieNodo (Just True) []), ('b', TrieNodo Nothing [('a', TrieNodo (Just True) [('d', TrieNodo Nothing [])])]), ('c', TrieNodo (Just True) [])]
-- es el Trie Bool de que tiene True en la raíz, tres hijos (a, b, y c), y, a su vez, b tiene como hijo a d.

-- Definiciones de Show

instance (Show a) => Show (RoseTree a) where
  show = showRoseTree 0
    where
      showRoseTree :: (Show a) => Int -> RoseTree a -> String
      showRoseTree indent (Rose value children) =
        replicate indent ' '
          ++ show value
          ++ "\n"
          ++ concatMap (showRoseTree (indent + 2)) children

instance (Show a) => Show (AT a) where
  show = showAT 0
    where
      showAT :: (Show a) => Int -> AT a -> String
      showAT _ Nil = replicate 2 ' ' ++ "Nil"
      showAT indent (Tern value left middle right) =
        replicate indent ' '
          ++ show value
          ++ "\n"
          ++ showSubtree (indent + 2) left
          ++ showSubtree (indent + 2) middle
          ++ showSubtree (indent + 2) right

      showSubtree :: (Show a) => Int -> AT a -> String
      showSubtree indent subtree =
        case subtree of
          Nil -> replicate indent ' ' ++ "Nil\n"
          _ -> showAT indent subtree

instance (Show a) => Show (Trie a) where
  show = showTrie ""
    where
      showTrie :: (Show a) => String -> Trie a -> String
      showTrie indent (TrieNodo maybeValue children) =
        let valueLine = case maybeValue of
              Nothing -> indent ++ "<vacío>\n"
              Just v -> indent ++ "Valor: " ++ show v ++ "\n"
            childrenLines = concatMap (\(c, t) -> showTrie (indent ++ "  " ++ [c] ++ ": ") t) children
         in valueLine ++ childrenLines

-- Ejercicio 1
procVacio :: Procesador a b
procVacio = const []

procId :: Procesador a a
procId a = [a]

procCola :: Procesador [a] a
procCola = tail

procHijosRose :: Procesador (RoseTree a) (RoseTree a)
procHijosRose (Rose _ hijos) = hijos

procHijosAT :: Procesador (AT a) (AT a)
procHijosAT a = case a of
  Nil -> []
  Tern raiz h1 h2 h3 -> [h1, h2, h3]

procRaizTrie :: Procesador (Trie a) (Maybe a)
procRaizTrie (TrieNodo raiz hijos) = case raiz of
  Nothing -> [Nothing]
  Just raiz -> [Just raiz]

procSubTries :: Procesador (Trie a) (Char, Trie a)
procSubTries (TrieNodo _ hijos) = hijos

-- Ejercicio 2
foldAT :: (a -> b -> b -> b -> b) -> b -> AT a -> b
foldAT f b Nil = b
foldAT f b (Tern a ri rc rd) = f a (rec ri) (rec rc) (rec rd)
  where
    rec = foldAT f b

foldRose :: (a -> [b] -> b) -> RoseTree a -> b
foldRose fRose (Rose n hijos) = fRose n (map rec hijos)
  where
    rec = foldRose fRose

foldTrie :: (Maybe a -> [(Char, b)] -> b) -> Trie a -> b
foldTrie f (TrieNodo x list) = f x (map recTrie list)
  where
    recTrie (a, b) = (a, foldTrie f b)

-- Ejercicio 3
unoxuno :: Procesador [a] [a]
unoxuno = map (: []) -- esto espera el a para pegarlo a una lista.

sufijos :: Procesador [a] [a]
sufijos = foldr (\x acc -> (x : head acc) : acc) [[]]

-- Ejercicio 4
preorder :: Procesador (AT a) a
preorder = foldAT (\x ri rc rd -> [x] ++ ri ++ rc ++ rd) []

postorder :: Procesador (AT a) a
postorder = foldAT (\x ri rc rd -> ri ++ rc ++ rd ++ [x]) []

inorder :: Procesador (AT a) a
inorder = foldAT (\x ri rc rd -> ri ++ rc ++ [x] ++ rd) []

-- Ejercicio 5
preorderRose :: Procesador (RoseTree a) a
preorderRose = foldRose (\x rec -> x : concat rec)

hojasRose :: Procesador (RoseTree a) a
hojasRose =
  foldRose
    ( \x acc -> case acc of
        [] -> [x]
        _ -> concat acc
    )

ramasRose :: Procesador (RoseTree a) [a]
ramasRose =
  foldRose
    ( \x rec -> case rec of
        [] -> [[x]]
        _ -> map (x :) (concat rec)
    )

-- Ejercicio 6
caminos :: Procesador (Trie a) String
caminos = foldTrie (\_ rec -> "" : concatMap (\(c, rec2) -> map ([c] ++) rec2) rec)

-- Ejercicio 7
palabras :: Procesador (Trie a) String
palabras =
  foldTrie
    ( \m rec -> case m of
        Nothing -> concatMap (\(c, rec2) -> map ([c] ++) rec2) rec
        Just x -> "" : concatMap (\(c, rec2) -> map ([c] ++) rec2) rec
    )

-- Ejercicio 8
-- 8.a)
ifProc :: (a -> Bool) -> Procesador a b -> Procesador a b -> Procesador a b
ifProc cond proc1 proc2 struct = if cond struct then proc1 struct else proc2 struct

-- 8.b)
(++!) :: Procesador a b -> Procesador a b -> Procesador a b
(++!) proc1 proc2 struct = proc1 struct ++ proc2 struct

-- 8.c)
(.!) :: Procesador b c -> Procesador a b -> Procesador a c
(.!) proc1 proc2 struct = concatMap proc1 (proc2 struct)

{-Estructuras de Test-}

testTreeNil :: AT Int
testTreeNil = Nil

testTreeRaiz :: AT Int  
testTreeRaiz = Tern 2 Nil Nil Nil

testTree1 :: AT Int
testTree1 =
  Tern
    16
    ( Tern
        1
        (Tern 9 Nil Nil Nil)
        (Tern 7 Nil Nil Nil)
        (Tern 2 Nil Nil Nil)
    )
    ( Tern
        14
        (Tern 0 Nil Nil Nil)
        (Tern 3 Nil Nil Nil)
        (Tern 6 Nil Nil Nil)
    )
    ( Tern
        10
        (Tern 8 Nil Nil Nil)
        (Tern 5 Nil Nil Nil)
        (Tern 4 Nil Nil Nil)
    )

testTree2 :: AT Int
testTree2 =
  Tern
    89
    ( Tern
        9
        ( Tern
            87
            ( Tern
                23
                ( Tern
                    101
                    (Tern 77 Nil Nil Nil)
                    Nil
                    Nil
                )
                Nil
                Nil
            )
            Nil
            Nil
        )
        Nil
        Nil
    )
    Nil
    Nil

testTree3 :: AT Int
testTree3 =
  Tern
    99
    ( Tern
        99
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
    )
    ( Tern
        99
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
    )
    ( Tern
        99
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
    )

testTree4 :: AT Int
testTree4 =
  Tern
    1
    ( Tern
        2
        ( Tern
            5
            (Tern 14 Nil Nil Nil)
            (Tern 15 Nil Nil Nil)
            (Tern 16 Nil Nil Nil)
        )
        ( Tern
            6
            (Tern 17 Nil Nil Nil)
            (Tern 18 Nil Nil Nil)
            (Tern 19 Nil Nil Nil)
        )
        ( Tern
            7
            (Tern 20 Nil Nil Nil)
            (Tern 21 Nil Nil Nil)
            (Tern 22 Nil Nil Nil)
        )
    )
    ( Tern
        3
        ( Tern
            8
            (Tern 23 Nil Nil Nil)
            (Tern 24 Nil Nil Nil)
            (Tern 25 Nil Nil Nil)
        )
        ( Tern
            9
            (Tern 26 Nil Nil Nil)
            (Tern 27 Nil Nil Nil)
            (Tern 28 Nil Nil Nil)
        )
        ( Tern
            10
            (Tern 29 Nil Nil Nil)
            (Tern 30 Nil Nil Nil)
            (Tern 31 Nil Nil Nil)
        )
    )
    ( Tern
        4
        ( Tern
            11
            (Tern 32 Nil Nil Nil)
            (Tern 33 Nil Nil Nil)
            (Tern 34 Nil Nil Nil)
        )
        ( Tern
            12
            (Tern 35 Nil Nil Nil)
            (Tern 36 Nil Nil Nil)
            (Tern 37 Nil Nil Nil)
        )
        ( Tern
            13
            (Tern 38 Nil Nil Nil)
            (Tern 39 Nil Nil Nil)
            (Tern 40 Nil Nil Nil)
        )
    )

testTree5 :: AT Int
testTree5 =
  Tern
    15
    ( Tern
        8
        Nil
        ( Tern
            22
            Nil
            Nil
            ( Tern
                34
                ( Tern
                    54
                    Nil
                    ( Tern
                        32
                        Nil
                        Nil
                        (Tern 88 Nil Nil Nil)
                    )
                    Nil
                )
                Nil
                Nil
            )
        )
        Nil
    )
    Nil
    Nil

testTree6 :: AT Char
testTree6 =
  Tern
    'a'
    ( Tern
        'a'
        ( Tern
            'v'
            (Tern 'p' Nil Nil Nil)
            (Tern 'e' Nil Nil Nil)
            (Tern 'r' Nil Nil Nil)
        )
        ( Tern
            'i'
            (Tern 'o' Nil Nil Nil)
            (Tern 'n' Nil Nil Nil)
            (Tern 'v' Nil Nil Nil)
        )
        ( Tern
            'v'
            (Tern 's' Nil Nil Nil)
            (Tern 'e' Nil Nil Nil)
            (Tern 'x' Nil Nil Nil)
        )
    )
    ( Tern
        'a'
        (Tern 'o' Nil Nil Nil)
        (Tern 's' Nil Nil Nil)
        (Tern 'o' Nil Nil Nil)
    )
    ( Tern
        'a'
        Nil
        Nil
        Nil
    )

testTree7 :: AT Int
testTree7 = Tern 2 (Tern 3 Nil Nil Nil) (Tern 4 Nil Nil Nil) (Tern 5 Nil Nil Nil)

testTrieNil :: Trie String
testTrieNil = TrieNodo Nothing []

testTrieRaiz :: Trie String
testTrieRaiz = TrieNodo (Just "inicio") []

testTrieCorto :: Trie String 
testTrieCorto = TrieNodo (Just "inicio") [('a', TrieNodo (Just "fin") [])]

testTrie1 :: Trie Bool
testTrie1 =
  TrieNodo
    Nothing
    [ ('a', TrieNodo (Just True) []),
      ( 'b',
        TrieNodo
          Nothing
          [ ( 'a',
              TrieNodo
                (Just True)
                [('d', TrieNodo Nothing [])]
            )
          ]
      ),
      ('c', TrieNodo (Just True) [])
    ]

testTrie2 :: Trie String
testTrie2 = TrieNodo (Just "Hola") []

testTrie3 :: Trie String
testTrie3 = TrieNodo (Just "Raíz") [('a', TrieNodo (Just "A") []), ('b', TrieNodo (Just "B") [])]

testTrie4 :: Trie String
testTrie4 = TrieNodo Nothing [('x', TrieNodo (Just "X") []), ('y', TrieNodo (Just "Y") [])]

testTrie5 :: Trie String
testTrie5 = TrieNodo (Just "Inicio") [('c', TrieNodo Nothing []), ('d', TrieNodo (Just "Fin") [])]

testTrie6:: Trie String
testTrie6 =
  TrieNodo Nothing
    [ ('e', TrieNodo (Just "elefante")
        [ ('s', TrieNodo (Just "espejo") [])
        , ('n', TrieNodo (Just "nube") [])
        ])
    , ('f', TrieNodo (Just "flor")
        [ ('r', TrieNodo (Just "rojo") [])
        , ('e', TrieNodo (Just "estrella") [])
        ])
    , ('m', TrieNodo Nothing
        [ ('a', TrieNodo (Just "murciélago") [])
        , ('e', TrieNodo (Just "mesa") [])
        ])
    ]

testRoseNil :: RoseTree Int
testRoseNil = Rose 0 []

testRose1 :: RoseTree Int
testRose1 =
  Rose
    1
    [ Rose
        2
        [ Rose 4 [],
          Rose 5 []
        ],
      Rose
        3
        [ Rose 6 [],
          Rose
            7
            [ Rose 8 [],
              Rose 9 []
            ]
        ]
    ]

testRose2 :: RoseTree Int
testRose2 = Rose 1 [Rose 2 [], Rose 3 []]

testRose3 :: RoseTree Int
testRose3 = Rose 10 [Rose 2 [Rose 3 []], Rose 4 []]

testRose4 :: RoseTree Int
testRose4 =
  Rose 1
    [ Rose 2
        [ Rose 8 []
        , Rose 9 []
        ]
    , Rose 3 
        [ Rose 4 
            [ Rose 10 []
            ]
        , Rose 5 
            [ Rose 11 []
            , Rose 12 []
            ]
        ]
    , Rose 6 
        [ Rose 7 []]
    ]


{-Tests-}

main :: IO Counts
main = do runTestTT allTests

allTests =
  test
    [ -- Reemplazar los tests de prueba por tests propios
      "ejercicio1" ~: testsEj1,
      "ejercicio2" ~: testsEj2,
      "ejercicio3" ~: testsEj3,
      "ejercicio4" ~: testsEj4,
      "ejercicio5" ~: testsEj5,
      "ejercicio6" ~: testsEj6,
      "ejercicio7" ~: testsEj7,
      "ejercicio8a" ~: testsEj8a,
      "ejercicio8b" ~: testsEj8b,
      "ejercicio8c" ~: testsEj8c
    ]

testsEj1 =
  test
    [ -- Casos de test para el ejercicio 1,a)
      procVacio testTree1 ~=? ([] :: [AT Int]), -- Caso de test 1 : "AT"
      procVacio testRose1 ~=? ([] :: [RoseTree String]), -- Caso de test 2 : "Rose"
      procVacio testTrie1 ~=? ([] :: [Trie Bool]), -- CasoS de test 3 : "Tree"
      procVacio testTree6 ~=? ([] :: [AT Char]), -- Caso de test 4 : "lo que sea"
      ---- Casos de test 1,b)
      procId testTree1 ~=? [testTree1], -- Caso de test 1 : "una estructura"
      procId (procId testTree1) ~=? [[testTree1]], -- Caso de test 3 : "combinacion consigo mismo"
      -- Casos de test 1,c)
      procCola [testTree1] ~=? [], -- Caso de test 1 : "un elemento"
      procCola [testTree1,testTree2,testTree3] ~=? [testTree2,testTree3], -- Caso de test 2 : "con varios elementos"
      procCola [procCola [testTree1,testTree2,testTree3]] ~=? [], -- Caso de test 3 : "combinacion"
      -- Casos de test 1,d)
      procHijosRose testRoseNil ~=? [], -- Caso de test 1 : "sin hijos de raiz"
      procHijosRose testRose1 ~=? [ Rose 2 [ Rose 4 [], Rose 5 []], Rose 3 [ Rose 6 [], Rose 7 [ Rose 8 [], Rose 9 [] ]]], 
      procHijosRose testRose2 ~=? [Rose 2 [], Rose 3 [] ], 
      procHijosRose testRose4 ~=? [ Rose 2 [ Rose 8 [], Rose 9 [] ], Rose 3 [ Rose 4 [ Rose 10 [] ], Rose 5 [ Rose 11 [], Rose 12 [] ] ], Rose 6 [ Rose 7 [] ] ], --Caso de test 4 : "un poco mas largo"
    -- Casos de test 1,e)
      procHijosAT testTreeNil ~=? [], -- Caso de test 1 : "vacio"
      procHijosAT testTreeRaiz ~=? [Nil,Nil,Nil], -- Caso de test 2 : "Se considera nodo"
      procHijosAT testTree3 ~=? [Tern
        99
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
    ,
    Tern
        99
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
    ,
     Tern
        99
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
        ( Tern
            99
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
            (Tern 99 Nil Nil Nil)
        )
    ], -- Caso de test 3 : "ejemplo extenso"
       -- Casos de test 1,f) 
      procRaizTrie testTrieNil ~=? [Nothing], -- "Caso 1 : "sin nada" 
      procRaizTrie testTrieRaiz ~=? [Just "inicio"], -- "Caso 2 : "valor en la raiz"
      procRaizTrie testTrie1 ~=? [Nothing], -- "Caso 3 : "Caso largo"
       -- Casos de test 1,g) 
      procSubTries testTrieNil ~=? [], -- "Caso 1 : "sin subarbol"
      procSubTries testTrie6 ~=? [ ('e', TrieNodo (Just "elefante")
        [ ('s', TrieNodo (Just "espejo") [])
        , ('n', TrieNodo (Just "nube") [])
        ])
    , ('f', TrieNodo (Just "flor")
        [ ('r', TrieNodo (Just "rojo") [])
        , ('e', TrieNodo (Just "estrella") [])
        ])
    , ('m', TrieNodo Nothing
        [ ('a', TrieNodo (Just "murciélago") [])
        , ('e', TrieNodo (Just "mesa") [])
        ])
    ], -- "Caso 4 : Caso extenso"
    procSubTries testTrieCorto ~=? [('a', TrieNodo (Just "fin") [])] -- "Caso de test 3 : Caso corto"
    ]

testsEj2 =
  test
    [ -- Casos de test para el ejercicio 2
      -- ejercicio 2a
      foldAT (\a b1 b2 b3 -> a + b1 + b2 + b3) 0 Nil
        ~=? 0,
      foldAT (\a b1 b2 b3 -> a + b1 + b2 + b3) 0 testTree2
        ~=? 386,
      foldAT (\a b1 b2 b3 -> a * (b1 + b2 + b3)) 1 testTree7
        ~=? 72,
      foldAT (\a b1 b2 b3 -> a + b1 + b2 + b3) 0 testTree3
        ~=? 3960,
      -- ejercicio 2b
      foldRose (\n hijos -> n + sum hijos) testRoseNil
        ~=? 0,
      foldRose (\n hijos -> n + sum hijos) testRose1
        ~=? 45,
      foldRose (\n hijos -> n + sum hijos) testRose2
        ~=? 6,
      foldRose (\n hijos -> n + sum hijos) testRose3
        ~=? 19,
      foldRose (\n hijos -> n + sum hijos) testRose4
        ~=? 78,
      -- ejercicio 2c
      foldTrie (\r hijos -> maybe "" id r ++ map fst hijos) testTrie2
        ~=? "Hola",
      foldTrie (\r hijos -> maybe "" id r ++ map fst hijos) testTrie3
        ~=? "Raízab",
      foldTrie (\r hijos -> maybe "" id r ++ map fst hijos) testTrie4
        ~=? "xy",
      foldTrie (\r hijos -> maybe "" id r ++ map fst hijos) testTrie5
        ~=? "Iniciocd"
    ]

emptyList :: [a]
emptyList = []
testsEj3 =
  test
    [ -- Casos de test para el ejercicio 3a)
      unoxuno [testTree1,testTree2,testTree3] ~=? [[testTree1],[testTree2],[testTree3]],
      unoxuno [testTrie1] ~=? [[testTrie1]],
      unoxuno [1,2,3,4] ~=? [[1],[2],[3],[4]],
      -- Casos de test para el ejercicio 3b)
      sufijos [1,2,3,4] ~=? [[1,2,3,4],[2,3,4],[3,4],[4],[]],
      sufijos "hola" ~=? ["hola","ola","la","a",""]
    ]

testsEj4 =
  test
    [ -- Casos de test para el ejercicio 4
      -- ejercicio 4a
      preorder testTreeNil
        ~=? [],
      preorder testTree1
        ~=? [16, 1, 9, 7, 2, 14, 0, 3, 6, 10, 8, 5, 4],
      preorder testTree2
        ~=? [89, 9, 87, 23, 101, 77],
      preorder testTree3
        ~=? [99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99],
      preorder testTree4
        ~=? [1, 2, 5, 14, 15, 16, 6, 17, 18, 19, 7, 20, 21, 22, 3, 8, 23, 24, 25, 9, 26, 27, 28, 10, 29, 30, 31, 4, 11, 32, 33, 34, 12, 35, 36, 37, 13, 38, 39, 40],
      preorder testTree5
        ~=? [15, 8, 22, 34, 54, 32, 88],
      preorder testTree6
        ~=? "aavperionvvsexaosoa",
      preorder testTree7
        ~=? [2, 3, 4, 5],
      -- ejercicio 4b
      preorder testTreeNil
        ~=? [],
      postorder testTree1
        ~=? [9, 7, 2, 1, 0, 3, 6, 14, 8, 5, 4, 10, 16],
      postorder testTree2
        ~=? [77, 101, 23, 87, 9, 89],
      postorder testTree3
        ~=? [99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99],
      postorder testTree4
        ~=? [14, 15, 16, 5, 17, 18, 19, 6, 20, 21, 22, 7, 2, 23, 24, 25, 8, 26, 27, 28, 9, 29, 30, 31, 10, 3, 32, 33, 34, 11, 35, 36, 37, 12, 38, 39, 40, 13, 4, 1],
      postorder testTree5
        ~=? [88, 32, 54, 34, 22, 8, 15],
      postorder testTree6
        ~=? "pervonvisexvaosoaaa",
      postorder testTree7
        ~=? [3, 4, 5, 2],
      -- ejercicio 4c
      preorder testTreeNil
        ~=? [],
      inorder testTree1
        ~=? [9, 7, 1, 2, 0, 3, 14, 6, 16, 8, 5, 10, 4],
      inorder testTree2
        ~=? [77, 101, 23, 87, 9, 89],
      inorder testTree3
        ~=? [99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99],
      inorder testTree4
        ~=? [14, 15, 5, 16, 17, 18, 6, 19, 2, 20, 21, 7, 22, 23, 24, 8, 25, 26, 27, 9, 28, 3, 29, 30, 10, 31, 1, 32, 33, 11, 34, 35, 36, 12, 37, 4, 38, 39, 13, 40],
      inorder testTree5
        ~=? [22, 32, 88, 54, 34, 8, 15],
      inorder testTree6
        ~=? "pevronivasevxosaoaa",
      inorder testTree7
        ~=? [3, 4, 2, 5]
    ]

testsEj5 =
  test
    [ -- Casos de test para el ejercicio 5
      -- ejercicio 5a
      preorderRose testRoseNil
        ~=? [0],
      preorderRose testRose1
        ~=? [1, 2, 4, 5, 3, 6, 7, 8, 9],
      preorderRose testRose2
        ~=? [1, 2, 3],
      preorderRose testRose3
        ~=? [10, 2, 3, 4],
      preorderRose testRose4
        ~=? [1,2,8,9,3,4,10,5,11,12,6,7],
      -- ejericio 5b
      preorderRose testRoseNil
        ~=? [0],
      hojasRose testRose1
        ~=? [4, 5, 6, 8, 9],
      hojasRose testRose2
        ~=? [2, 3],
      hojasRose testRose3
        ~=? [3, 4],
      hojasRose testRose4
        ~=? [8,9,10,11,12,7],
      -- ejercicio 5c
      preorderRose testRoseNil
        ~=? [0],
      ramasRose testRose1
        ~=? [[1, 2, 4], [1, 2, 5], [1, 3, 6], [1, 3, 7, 8], [1, 3, 7, 9]],
      ramasRose testRose2
        ~=? [[1, 2], [1, 3]],
      ramasRose testRose3
        ~=? [[10, 2, 3], [10, 4]],
      ramasRose testRose4
        ~=? [[1,2,8],[1,2,9],[1,3,4,10],[1,3,5,11],[1,3,5,12],[1,6,7]]
    ]

testsEj6 =
  test
    [ -- Casos de test para el ejercicio 6
      caminos testTrie1
        ~=? ["", "a", "b", "ba", "bad", "c"],
      caminos testTrie2
        ~=? [""],
      caminos testTrie3
        ~=? ["", "a", "b"],
      caminos testTrie4
        ~=? ["", "x", "y"],
      caminos testTrie5
        ~=? ["", "c", "d"]
    ]

testsEj7 =
  [ -- Casos de test para el ejercicio 7
    palabras testTrie1
      ~=? ["a", "ba", "c"],
    palabras testTrie2
      ~=? [""],
    palabras testTrie3
      ~=? ["", "a", "b"],
    palabras testTrie4
      ~=? ["x", "y"],
    palabras testTrie5
      ~=? ["", "d"]
  ]

testsEj8a =
  test
    [ -- Casos de test para el ejercicio 8a
      ifProc (const True) preorder postorder testTreeNil
        ~=? preorder testTreeNil, -- Caso Nil
      ifProc (const True) preorder postorder testTree2
        ~=? preorder testTree2, -- Caso True AT
      ifProc (const False) preorder postorder testTree2
        ~=? postorder testTree2, -- Caso False AT
      ifProc (const False) hojasRose preorderRose testRose3
        ~=? preorderRose testRose3, -- Caso RoseT
      ifProc (const True) caminos palabras testTrie2
        ~=? caminos testTrie2 -- Caso Trie
    ]

testsEj8b =
  test
    [ -- Casos de test para el ejercicio 8b
      (procVacio ++! preorder) testTreeNil ~=? [], -- Caso de test 1 : "Vacio y Vacio"
      (preorder ++! postorder) testTree2 ~=? preorder testTree2 ++ postorder testTree2, -- Caso AT
      (hojasRose ++! preorderRose) testRose2 ~=? hojasRose testRose2 ++ preorderRose testRose2, -- caso Rose
      (caminos ++! palabras) testTrie2 ~=? caminos testTrie2 ++ palabras testTrie2 -- caso Trie
    ]

testsEj8c =
  test
    [ -- Casos de test para el ejercicio 8c
      ((\z->[0..z]) .! map (+1)) [1,3] ~=? [0,1,2,0,1,2,3,4], --caso gratis
      (inorder .! procHijosAT) testTree4 ~=? concatMap inorder (procHijosAT testTree4), -- caso AT
      (hojasRose .! procHijosRose) testRose3 ~=? concatMap hojasRose (procHijosRose testRose3) -- caso Rose
    ]