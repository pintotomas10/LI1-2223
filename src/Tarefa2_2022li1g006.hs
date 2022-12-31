{- |
Module      : Tarefa2_2022li1g006
Description : Geração contínua de um mapa
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 2 do projeto de LI1 em 2022/23.
-}
module Tarefa2_2022li1g006 where

import LI12223

import Tarefa1_2022li1g006

{- |

Para esta tarefa deveremos de implementar as seguintes condições:

estendeMapa: função que gera e cria linhas de mapa válidas pare serem adicionadas no topo de um dado mapa.

Para isso iremos precisar de duas funções importantes: proximosTerrenosValidos e proximosObstaculosValidos.

Para isso utiliza uma serie de funções auxiliares:

@
estendeMapa (Mapa l ((t,o):r)) a = Mapa l ((x,y):(t,o):r)
    where
        x = randVelocidade (randTerreno (proximosTerrenosValidos (Mapa l (reverse ((t,o):r)))) [] a) a
        y = proximosObstaculos l (randTerreno (proximosTerrenosValidos (Mapa l (reverse ((t,o):r)))) [] a) a []
@

== Exemplos de utilização:

>>> estendeMapa (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Relva, [Arvore,Nenhum,Nenhum,Arvore,Arvore])]) 4
Mapa 5 [(Estrada 1,[Nenhum,Nenhum,Carro,Nenhum,Nenhum]),(Relva,[Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Relva,[Arvore,Nenhum,Nenhum,Arvore,Arvore])]
>>> estendeMapa (Mapa 5 [(Relva, [Arvore,Arvore,Arvore,Arvore,Nenhum]),(Rio 4, [Tronco,Nenhum,Nenhum,Nenhum,Nenhum])]) 77
Mapa 5 [(Rio 1,[Tronco,Tronco,Nenhum,Nenhum,Tronco]),(Relva,[Arvore,Arvore,Arvore,Arvore,Nenhum]),(Rio 4,[Tronco,Nenhum,Nenhum,Nenhum,Nenhum])]

-}
estendeMapa :: Mapa -> Int -> Mapa
estendeMapa (Mapa l ((t,o):r)) a = Mapa l (init ((x,y):(t,o):r))
    where
        x = randVelocidade (randTerreno (proximosTerrenosValidos (Mapa l (reverse ((t,o):r)))) [] a) a
        y = proximosObstaculos l (randTerreno (proximosTerrenosValidos (Mapa l (reverse ((t,o):r)))) [] a) a []
        
-- |proximosTerrenosValidos: indica quais são os proximos terrenos possiveis de acordo com os terrenos anteriores.
proximosTerrenosValidos :: Mapa -> [Terreno]
proximosTerrenosValidos (Mapa _ []) = [Relva, Estrada 0, Rio 0]
proximosTerrenosValidos (Mapa _ [(Rio _,_),(Rio _,_),(Rio _,_),(Rio _,_)]) = [Relva,Estrada 0]
proximosTerrenosValidos (Mapa _ [(Estrada _,_),(Estrada _,_),(Estrada _,_),(Estrada _,_),(Estrada _,_)]) = [Relva,Rio 0]
proximosTerrenosValidos (Mapa _ [(Relva,_),(Relva,_),(Relva,_),(Relva,_),(Relva,_)]) = [Estrada 0, Rio 0]
proximosTerrenosValidos (Mapa a ((terreno,_):resto)) = proximosTerrenosValidos (Mapa a resto)

{- | 
proximosObstaculosValidos: indica quais são os próximos obstáculos possiveis de acordo com os anteriores.
rioProx: função auxiliar que ajuda a indicar quais são os próximos obstáculos possiveis no Rio de acordo com os anteriores.
estradaProx: função auxiliar que ajuda a indicar quais são os próximos obstáculos possiveis na Estrada de acordo com os anteriores.
relvaProx: função auxiliar que ajuda a indicar quais são os próximos obstáculos possiveis na Relva de acordo com os anteriores.
-}
proximosObstaculosValidos :: Largura -> (Terreno, [Obstaculo]) -> [Obstaculo]
proximosObstaculosValidos l (Rio v,obst) = rioProx l obst
   where
    rioProx :: Largura -> [Obstaculo] -> [Obstaculo]
    rioProx l x | l == length x = []
                | l - length x == 1 && auxNadar x = [Tronco]
                | otherwise = if (auxNenhum x || (l - length x >= 2)) && auxTronco (Rio 0) x 1 then [Nenhum,Tronco] else [Nenhum]
proximosObstaculosValidos l (Estrada v,obst) = estradaProx l obst
   where
    estradaProx :: Largura -> [Obstaculo] -> [Obstaculo]
    estradaProx l x | l == length x = []
                    | otherwise = if (auxNenhum x || (l - length x >= 2)) && auxCarro (Estrada 0) x 1 then [Nenhum,Carro] else [Nenhum]
proximosObstaculosValidos l (Relva,obst) = relvaProx l obst
   where
    relvaProx :: Largura -> [Obstaculo] -> [Obstaculo]
    relvaProx l x | l == length x = []
                  | otherwise = if auxNenhum x || (l - length x >= 2) then [Nenhum,Arvore] else [Nenhum]

-- |randVelocidade: cria uma velocidade aleatória para cada terreno que vai ser adicionado numa nova linha no topo do mapa.
randVelocidade :: Terreno -> Int -> Terreno
randVelocidade (Rio 0) n | n /= 0 = randVelocidade (Rio (mod n 4)) 0
                         | otherwise = Rio 1
randVelocidade (Rio y) 0 = Rio y
randVelocidade (Estrada 0) n | n /= 0 = randVelocidade (Estrada (mod n 4)) 0
                             | otherwise = Estrada 1
randVelocidade (Estrada y) 0 = Estrada y
randVelocidade Relva n = Relva

-- |randTerreno: cria um terreno aleatório para ser adicionado numa nova linha no topo do mapa
randTerreno :: [Terreno] -> [Terreno] -> Int -> Terreno
randTerreno (x:xs) [] 0 =  x
randTerreno [] (x:xs) 0 =  x
randTerreno (x:xs) _ 0 = x
randTerreno (x:xs) [] n = randTerreno xs [x] (n-1)
randTerreno (x:xs) y n = randTerreno xs (y ++ [x]) (n-1) 
randTerreno [] x n = randTerreno x [] n

-- |randObst: cria um obstaculo aleatório de acordo com a lista dada
randObst :: [Obstaculo] -> [Obstaculo] -> Int -> Obstaculo
randObst (x:xs) [] 0 = x
randObst [] (x:xs) 0 = x
randObst (x:xs) _ 0 = x
randObst (x:xs) [] n = randObst xs [x] (n-1)
randObst (x:xs) y n = randObst xs (y ++ [x]) (n-1) 
randObst [] x n = randObst x [] n

-- |proximosObstaculos: cria uma lista de obstáculos aleatórios para cada terreno que vai ser adicionado numa nova linha no topo do mapa
proximosObstaculos :: Largura -> Terreno -> Int -> [Obstaculo] -> [Obstaculo]
proximosObstaculos largura t n l | largura == length l = []
                                 | otherwise = x : proximosObstaculos largura t (mod (n+10) 7) (l++[x])
   where
     x = randObst (proximosObstaculosValidos largura (t,l)) [] n
