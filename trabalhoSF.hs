-- Definição das árvore sintática para representação dos programas:

data E = Num Int
      |Var String
      |Soma E E
      |Sub E E
      |Mult E E
      |Div E E
   deriving(Eq,Show)

data B = TRUE
      | FALSE
      | Not B
      | And B B
      | Or  B B
      | Leq E E    -- menor ou igual
      | Igual E E  -- verifica se duas expressões aritméticas são iguais
   deriving(Eq,Show)

data C = While B C
    | If B C C
    | Seq C C
    | Atrib E E
    | Skip
    | TenTimes C   ---- Executa o comando C 10 vezes
    | Repeat C B --- Repeat C until B: executa C enquanto B é falso
    | Loop E E C      ---- Loop e1 e2 c: executa (e2 - e1) vezes o comando C 
    | DuplaATrib E E E E -- recebe 2 variáveis e 2 expressões (DuplaATrib (Var v1) (Var v2) e1 e2) e faz v1:=e1 e v2:=e2
    | AtribCond B E E E --- AtribCond b (Var v1) e1 e2: se b for verdade, então faz v1:e1, se B for falso faz v1:=e2
    | Swap E E -- swap(x,y): troca o conteúdo das variáveis x e y 
   deriving(Eq,Show)                


-----------------------------------------------------
-----
----- As próximas funções, servem para manipular a memória (sigma)
-----
------------------------------------------------


--- A próxima linha de código diz que o tipo memória é equivalente a uma lista de tuplas, onde o
--- primeiro elemento da tupla é uma String (nome da variável) e o segundo um Inteiro
--- (conteúdo da variável):


type Memoria = [(String,Int)]

exSigma :: Memoria
exSigma = [ ("x", 10), ("temp",0), ("y",0)]


--- A função procuraVar recebe uma memória, o nome de uma variável e retorna o conteúdo
--- dessa variável na memória. Exemplo:
---
--- *Main> procuraVar exSigma "x"
--- 10


procuraVar :: Memoria -> String -> Int
procuraVar [] s = error ("Variavel " ++ s ++ " nao definida no estado")
procuraVar ((s,i):xs) v
  | s == v     = i
  | otherwise  = procuraVar xs v


--- A função mudaVar, recebe uma memória, o nome de uma variável e um novo conteúdo para essa
--- variável e devolve uma nova memória modificada com a varíável contendo o novo conteúdo. A
--- chamada
---
--- *Main> mudaVar exSigma "temp" 20
--- [("x",10),("temp",20),("y",0)]
---
---
--- essa chamada é equivalente a operação exSigma[temp->20]

mudaVar :: Memoria -> String -> Int -> Memoria
mudaVar [] v n = error ("Variavel " ++ v ++ " nao definida no estado")
mudaVar ((s,i):xs) v n
  | s == v     = ((s,n):xs)
  | otherwise  = (s,i): mudaVar xs v n


-------------------------------------
---
--- Completar os casos comentados das seguintes funções:
---
---------------------------------




ebigStep :: (E,Memoria) -> Int
ebigStep (Var x,s) = procuraVar s x
ebigStep (Num n,s) = n
ebigStep (Soma e1 e2,s)  = ebigStep (e1,s) + ebigStep (e2,s)
ebigStep (Sub e1 e2,s)  = ebigStep (e1,s) - ebigStep (e2,s)
ebigStep (Mult e1 e2,s)  = ebigStep (e1,s) * ebigStep (e2,s)
ebigStep(Div e1 e2,s) = ebigStep (e1,s) `div` ebigStep (e2,s)

---------------------------------

bbigStep :: (B,Memoria) -> Bool
bbigStep (TRUE,s)  = True
bbigStep (FALSE,s) = False
bbigStep (Not b,s) 
   | bbigStep (b,s) == True     = False
   | otherwise                  = True 

bbigStep (And b1 b2, s)
  | bbigStep (b1, s) == True = bbigStep (b2, s)
  | otherwise = False

bbigStep (Or b1 b2, s)
  | bbigStep (b1, s) == False = bbigStep (b2, s)
  | otherwise = True

bbigStep (Leq e1 e2,s) = ebigStep (e1,s) <= ebigStep (e2,s)
bbigStep (Igual e1 e2,s) = ebigStep (e1,s) == ebigStep (e2,s)

---------------------------------

cbigStep :: (C,Memoria) -> (C,Memoria)
cbigStep (Skip,s) = (Skip,s)
cbigStep (If b c1 c2,s)
  | bbigStep (b, s) == True = cbigStep (c1, s)
  | otherwise = cbigStep (c2, s)  

cbigStep (Seq c1 c2,s) = let (r1, s1) = cbigStep (c1, s) in cbigStep (c2, s1)
cbigStep (Atrib (Var x) e,s) = (Skip, mudaVar s x (ebigStep (e, s)))
--     While B C
cbigStep (While b c, s)
  | bbigStep (b, s) = cbigStep (Seq c (While b c), s)
  | otherwise       = (Skip, s)

-- TenTimes C   ---- Executa o comando C 10 vezes
cbigStep (TenTimes c, s) = cbigStep (tentativa 10, s)
  where
    tentativa 0 = Skip
    tentativa n = Seq c (tentativa (n - 1))

-- Repeat C B --- Repeat C until B: executa C enquanto B é falso
cbigStep (Repeat c b, s) =
  let (r1, s1) = cbigStep (c, s)
    in if bbigStep (b, s1)
        then (Skip, s1)
        else cbigStep (Repeat c b, s1)

-- Loop E E C      ---- Loop e1 e2 c: executa (e2 - e1) vezes o comando C 
cbigStep (Loop e1 e2 c, s)
  | ebigStep (e1, s) >= ebigStep (e2, s) = (Skip, s)
  | otherwise =
        let (r1, s1) = cbigStep (c, s)
         in cbigStep (Loop (Soma e1 (Num 1)) e2 c, s1)

-- DuplaATrib E E E E -- recebe 2 variáveis e 2 expressões (DuplaATrib (Var v1) (Var v2) e1 e2) e faz v1:=e1 e v2:=e2
cbigStep (DuplaATrib (Var v1) (Var v2) e1 e2, s) = 
  let val1 = ebigStep (e1, s)
      val2 = ebigStep (e2, s)
      s'   = mudaVar s v1 val1
      s''  = mudaVar s' v2 val2
  in (Skip, s'')

--AtribCond B E E E --- AtribCond b (Var v1) e1 e2: se b for verdade, então faz v1:e1, se B for falso faz v1:=e2
cbigStep (AtribCond b (Var v1) e1 e2, s)
  | bbigStep (b, s) == True = cbigStep (Atrib (Var v1) e1, s)
  | otherwise = cbigStep (Atrib (Var v1) e2, s)
  
-- Swap E E -- swap(x,y): troca o conteúdo das variáveis x e y 
cbigStep (Swap (Var v1) (Var v2), s) = cbigStep (DuplaATrib (Var v1) (Var v2) (Var v2) (Var v1), s)

--------------------------------------
---
--- Exemplos de programas para teste
---
--- O ALUNO DEVE IMPLEMENTAR EXEMPLOS DE PROGRAMAS QUE USEM:
--- * Loop
--- * Dupla Atribuição
--- * Repeat until
--- * swap
--- * atrib cond
-------------------------------------

exSigma2 :: Memoria
exSigma2 = [("x",3), ("y",0), ("z",0)]


---
--- O progExp1 é um programa que usa apenas a semântica das expressões aritméticas. Esse
--- programa já é possível rodar com a implementação inicial  fornecida:

progExp1 :: E
progExp1 = Soma (Num 3) (Soma (Var "x") (Var "y"))

---
--- para rodar:
-- *Main> ebigStep (progExp1, exSigma)
-- 13
-- *Main> ebigStep (progExp1, exSigma2)
-- 6

--- Para rodar os próximos programas é necessário primeiro implementar as regras da semântica
---


---
--- Exemplos de expressões booleanas:


teste1 :: B
teste1 = (Leq (Soma (Num 3) (Num 3))  (Mult (Num 2) (Num 3)))

teste2 :: B
teste2 = (Leq (Soma (Var "x") (Num 3))  (Mult (Num 2) (Num 3)))


---
-- Exemplos de Programas Imperativos:

testec1 :: C
testec1 = (Seq (Seq (Atrib (Var "z") (Var "x")) (Atrib (Var "x") (Var "y"))) 
               (Atrib (Var "y") (Var "z")))

fatorial :: C
fatorial = (Seq (Atrib (Var "y") (Num 1))
                (While (Not (Igual (Var "x") (Num 1)))
                       (Seq (Atrib (Var "y") (Mult (Var "y") (Var "x")))
                            (Atrib (Var "x") (Sub (Var "x") (Num 1))))))

--------------------------------------
-- Exemplos de programas para teste

-- 1. Exemplo usando Loop

exLoop :: C
exLoop = Loop (Num 2) (Num 5) (Atrib (Var "z") (Soma (Var "z") (Num 5)))

-- O que faz: Soma 5 à variável "z" repetidamente por (5 - 2) = 3 vezes
-- Comando: cbigStep (exLoop, exSigma2)
-- Resultado esperado: (Skip,[("x",3),("y",0),("z",15)])

-- 2. Exemplo usando Dupla Atribuição

exDuplaAtrib :: C
exDuplaAtrib = DuplaATrib (Var "y") (Var "z") (Num 40) (Num 80)

-- O que faz: altera o valor de duas variáveis simultaneamente
-- Comando: cbigStep (exDuplaAtrib, exSigma2)
-- Resultado esperado: (Skip,[("x",3),("y",40),("z",80)])

-- 3. Exemplo usando Repeat until

exRepeat :: C
exRepeat = Repeat (Atrib (Var "x") (Mult (Var "x") (Num 2))) (Leq (Num 10) (Var "x"))

-- O que faz: Multiplica "x" por 2 repetidamente até que "x" seja maior ou igual a 10.
-- Comando: cbigStep (exRepeat, exSigma2)
-- Resultado esperado: (Skip,[("x",12),("y",0),("z",0)])

-- 4. Exemplo usando Atribuição Condicional

exAtribCond :: C
exAtribCond = AtribCond (Igual (Var "x") (Num 3)) (Var "y") (Num 500) (Num 999)

-- O que faz: Se "x" for igual a 3, bota 500 em "y". Senão, bota 999.
-- Comando: cbigStep (exAtribCond, exSigma2)
-- Resultado esperado: (Skip,[("x",3),("y",500),("z",0)])

-- 5. Exemplo usando Swap

exSwap :: C
exSwap = Swap (Var "x") (Var "y")

-- O que faz: troca os valores atuais de "x" e "y"
-- Comando: cbigStep (exSwap, exSigma2)
-- Resultado esperado: (Skip,[("x",0),("y",3),("z",0)])