{- |
Module      : Tarefa3_2022li1g006
Description : Movimentação do personagem e obstáculos
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 3 do projeto de LI1 em 2022/23.
-}
module Tarefa3_2022li1g006 where

import LI12223   

{- |
animaJogo: movimenta os obstáculos do terreno de acordo com a jogada dada
-}
animaJogo :: Jogo -> Jogada -> Jogo
--animaJogo (Jogador (a,b)) (Mapa l ((x,y:ys):r)) Parado = andarJogo x (y:ys) && movimentar (Jogador (a,b)) Parado && andarTroncos (Jogador (a,b)) x (y:ys) Parado && animaJogo (Jogador (a,b)) (Mapa l r) Parado
--animaJogo (Jogador (a,b)) (Mapa l ((x,y:ys):r)) Move Direcao = andarJogo x (y:ys) && movimentar (Jogador (a,b)) Move Direcao && animaJogo (Jogador (a,b)) (Mapa l r) Move Direcao

{- | 
andarJogo: faz os obstaculos de cada terreno movimentarem-se na linha de acordo com a velocidade
-}
andarJogo :: Terreno -> [Obstaculo] -> [Obstaculo]
andarJogo (Rio v) l = andarLista v l
andarJogo (Estrada v) l = andarLista v l
andarJogo Relva l = l

{- | 
dropReverse: remove os 'a' ultimos elementos de uma lista
-}
dropReverse :: Int -> [a] -> [a]
dropReverse a l | a == 0 = l
                | otherwise = dropReverse (a-1) (init l)

{- | 
andarLista: faz os obstaculos movimentarem-se na linha de acordo com a velocidade
-}
andarLista :: Velocidade -> [Obstaculo] -> [Obstaculo]
andarLista 0 l = []
andarLista v l = andarListaAux (v-1) (init l) ++ [last l] ++ dropReverse v l
 where
  andarListaAux :: Velocidade -> [Obstaculo] -> [Obstaculo]
  andarListaAux 0 l = []
  andarListaAux v l = andarListaAux (v-1) (init l) ++ [last l]

{- |
movimentar:recebe a posição inicial do jogador e de acordo com a jogada dada dá a posição final do jogador
-}
movimentar :: Jogador -> Jogada -> Jogador
movimentar (Jogador (x,y)) Parado = (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Cima) = if x>1 && x<5 || y>=1 && y<5 then (Jogador (x,y+1)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Baixo) = if x>1 && x<5 || y>1 && y<=5 then (Jogador (x,y-1)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Esquerda) = if x>1 && x<=5 || y>1 && y<5 then (Jogador (x-1,y)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Direita) = if x>=1 && x<5 || y>1 && y<5 then (Jogador (x+1,y)) else (Jogador (x,y))

{- |
posicao: dada uma posição e uma lista de obstáculos, vê se nesse lugar existe tronco ou nenhum
-}
posicao :: Int -> [Obstaculo] -> Obstaculo
posicao n (h:t) | n == 1 = h
                | n>1 = posicao (n-1) t

{- |
andarTroncos: se a jogada dada for parado mas o jogador estiver num tronco, o jogador acompanha o movimentodo tronco
-}
andarTroncos :: Jogador -> Terreno -> [Obstaculo] -> Jogada -> Jogador
andarTroncos (Jogador (x,y)) (Rio v) (h:t) Parado | (posicao x (h:t)) == Tronco = (Jogador (x+v,y))
                                                  | otherwise = (Jogador (x,y))
{- |
eliminarUltimo: elimina o ultimo elemento de uma lista de obstáculos
-}
eliminarUltimo :: [Obstaculo] -> [Obstaculo]
eliminarUltimo [] = []
eliminarUltimo (h:t) = h : init t

{- |
deslocarObstaculos: ao desaparecer um obstáculo no lado do mapa ele aparece do outro lado do mapa
-}
deslocarObstaculos :: [Obstaculo] -> [Obstaculo]
deslocarObstaculos [] = []
deslocarObstaculos (h:t) = last t : h : eliminarUltimo t
