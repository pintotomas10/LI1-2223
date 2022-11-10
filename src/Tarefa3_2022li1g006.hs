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

movimentar :: Jogador -> Jogada -> Jogador
movimentar (Jogador (x,y)) Parado = (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Cima) = if x>1 && x<5 || y>=1 && y<5 then (Jogador (x,y+1)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Baixo) = if x>1 && x<5 || y>1 && y<=5 then (Jogador (x,y-1)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Esquerda) = if x>1 && x<=5 || y>1 && y<5 then (Jogador (x-1,y)) else (Jogador (x,y))
movimentar (Jogador (x,y)) (Move Direita) = if x>=1 && x<5 || y>1 && y<5 then (Jogador (x+1,y)) else (Jogador (x,y))


