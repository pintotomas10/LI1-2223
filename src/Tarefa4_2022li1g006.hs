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
auxForaMapa (Jogo (Jogador (a,b)) (Mapa l lista)) = (a >= l || a < 0) || (b >= length lista || b < 0)

auxAgua :: Jogo -> Bool
auxAgua (Jogo (Jogador c) m) = converteCordenadas c m == Nenhum && aux c m
  where
    aux :: Coordenadas -> Mapa -> Bool
    aux (x,y) (Mapa _ l) = auxTerreno (posicaoLista y l)
      where
        auxTerreno :: (Terreno,[Obstaculo]) -> Bool
        auxTerreno (Rio _,_) = True
        auxTerreno _ = False

auxDebaixoCarro :: Jogo -> Bool
auxDebaixoCarro (Jogo (Jogador c) m) = converteCordenadas c m == Carro

converteCordenadas :: Coordenadas -> Mapa -> Obstaculo
converteCordenadas (a,b) (Mapa _ lista) = aux (posicaoLista (length lista - 1 - b) lista)
  where
    aux :: (Terreno,[Obstaculo]) -> Obstaculo
    aux (_,x) = posicaoLista a x

posicaoLista :: Int -> [a] -> a
posicaoLista n (h:t) | n == 0 = h
                     | otherwise = posicaoLista (n-1) t