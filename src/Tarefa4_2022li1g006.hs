{- |
Module      : Tarefa4_2022li1g006
Description : Determinar se o jogo terminou
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 4 do projeto de LI1 em 2022/23.
-}
module Tarefa4_2022li1g006 where

import LI12223

jogoTerminou :: Jogo -> Bool
jogoTerminou jogo = auxForaMapa jogo || auxAgua jogo || auxDebaixoCarro jogo

auxForaMapa :: Jogo -> Bool
auxForaMapa (Jogador (a,b)) (Mapa l ((x,y:ys):r)) = undefined

auxAgua :: Jogo -> Bool
auxAgua (Jogador (a,b)) (Mapa l ((x,y:ys):r)) = undefined

auxDebaixoCarro :: Jogo -> Bool
auxDebaixoCarro (Jogador (a,b)) (Mapa l ((x,y:ys):r)) = undefined

converteCordenadas :: Coordenadas -> Mapa -> Obstaculo
converteCordenadas (a,b) (Mapa _ lista) = aux (posicaoLista (length lista - b) lista)
  where
    aux :: (Terreno,[Obstaculo]) -> Obstaculo
    aux (_,x) = posicaoLista a x

posicaoLista :: Int -> [a] -> a
posicaoLista n (h:t) | n == 1 = h
                | n>1 = posicaoLista (n-1) t