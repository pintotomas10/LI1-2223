{- |
Module      : Tarefa3_2022li1g006
Description : Movimentação do personagem e obstáculos
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 3 do projeto de LI1 em 2022/23.
-}
module Tarefa3_2022li1g006 where

import LI12223              

animaJogo :: Jogo -> Jogada -> Jogo
animaJogo = undefined

andarJogo :: Terreno -> [Obstaculo] -> [Obstaculo]
andarJogo (Rio v) l = andarLista v l
andarJogo (Estrada v) l = andarLista v l
andarJogo Relva l = l

dropReverse :: Int -> [a] -> [a]
dropReverse a l | a == 0 = l
                | otherwise = dropReverse (a-1) (init l)

andarLista :: Velocidade -> [Obstaculo] -> [Obstaculo]
andarLista 0 l = []
andarLista v l = andarListaAux (v-1) (init l) ++ [last l] ++ dropReverse v l
 where
  andarListaAux :: Velocidade -> [Obstaculo] -> [Obstaculo]
  andarListaAux 0 l = []
  andarListaAux v l = andarListaAux (v-1) (init l) ++ [last l]

movimentar :: Jogador -> Jogada -> Jogador
movimentar (Jogador (x,y)) Parado = (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Cima) = if x>1 && x<5 || y>=1 && y<5 then (Jogador (x,y+1)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Baixo) = if x>1 && x<5 || y>1 && y<=5 then (Jogador (x,y-1)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Esquerda) = if x>1 && x<=5 || y>1 && y<5 then (Jogador (x-1,y)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Direita) = if x>=1 && x<5 || y>1 && y<5 then (Jogador (x+1,y)) else (Jogador (x,y))


