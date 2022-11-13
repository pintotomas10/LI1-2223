{- |
Module      : Tarefa3_2022li1g006
Description : Movimentação do personagem e obstáculos
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 3 do projeto de LI1 em 2022/23.
-}
module Tarefa3_2022li1g006 where

import LI12223 

import Tarefa4_2022li1g006

{- |
animaJogo: movimenta os obstáculos do terreno de acordo com a jogada dada
-}
animaJogo :: Jogo -> Jogada -> Jogo
animaJogo (Jogo (Jogador c) (Mapa l lista)) jogada = Jogo (movimentar (Jogador c) jogada (Mapa l lista)) (Mapa l (andarJogoLista lista))

andarJogoLista :: [(Terreno,[Obstaculo])] -> [(Terreno,[Obstaculo])]
andarJogoLista [] = []
andarJogoLista ((x,y):xs) = (x,andarJogo x y) : andarJogoLista xs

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
movimentar :: Jogador -> Jogada -> Mapa -> Jogador
movimentar (Jogador (x,y)) Parado (Mapa l lista) | converteCordenadas (x,y) (Mapa l lista) == Tronco = moveJogador (x,y) (posicaoLista y lista)
                                                 | otherwise = Jogador (x,y)
   where
    moveJogador :: Coordenadas -> (Terreno,[Obstaculo]) -> Jogador
    moveJogador (x,y) (Rio v,obst) | (x+v) >= length obst = Jogador (v - abs(x - length obst),y)
                                   | otherwise = Jogador (x+v,y)
movimentar (Jogador (x,y)) (Move Cima) (Mapa l lista) | (length lista - 1) == y = Jogador (x,y)
                                                      | otherwise = Jogador (x,y+1)
movimentar (Jogador (x,y)) (Move Baixo) (Mapa l lista) | y == 0 = Jogador (x,y)
                                                       | otherwise = Jogador (x,y-1)
movimentar (Jogador (x,y)) (Move Esquerda) (Mapa l lista) | x == 0 = Jogador (x,y)
                                                          | otherwise = Jogador (x-1,y)
movimentar (Jogador (x,y)) (Move Direita) (Mapa l lista) | x == l - 1 = Jogador (x,y)
                                                         | otherwise = Jogador (x+1,y)
