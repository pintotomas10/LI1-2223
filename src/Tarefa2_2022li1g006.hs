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

estendeMapa :: Mapa -> Int -> Mapa
estendeMapa = undefined

proximosTerrenosValidos :: Mapa -> [Terreno]
proximosTerrenosValidos (Mapa _ []) = [Relva, Estrada 0, Rio 0]
proximosTerrenosValidos (Mapa _ [(Rio _,_),(Rio _,_),(Rio _,_),(Rio _,_)]) = [Relva,Estrada 0]
proximosTerrenosValidos (Mapa _ [(Estrada _,_),(Estrada _,_),(Estrada _,_),(Estrada _,_),(Estrada _,_)]) = [Relva,Rio 0]
proximosTerrenosValidos (Mapa _ [(Relva,_),(Relva,_),(Relva,_),(Relva,_),(Relva,_)]) = [Estrada 0, Rio 0]
proximosTerrenosValidos (Mapa a ((terreno,_):resto)) = proximosTerrenosValidos (Mapa a resto)

proximosObstaculosValidos :: Int -> (Terreno, [Obstaculo]) -> [Obstaculo]
proximosObstaculosValidos l (Rio v,obst) = rioProx l obst
   where
    rioProx :: Int -> [Obstaculo] -> [Obstaculo]
    rioProx l x | l == length x = []
                | otherwise = if (auxNenhum x || (l - length x >= 2)) && auxTronco (Rio 0) x 1 then [Nenhum,Tronco] else [Nenhum]
proximosObstaculosValidos l (Estrada v,obst) = estradaProx l obst
   where
    estradaProx :: Int -> [Obstaculo] -> [Obstaculo]
    estradaProx l x | l == length x = []
                    | otherwise = if (auxNenhum x || (l - length x >= 2)) && auxCarro (Estrada 0) x 1 then [Nenhum,Carro] else [Nenhum]
proximosObstaculosValidos l (Relva,obst) = relvaProx l obst
   where
    relvaProx :: Int -> [Obstaculo] -> [Obstaculo]
    relvaProx l x | l == length x = []
                  | otherwise = if auxNenhum x || (l - length x >= 2) then [Nenhum,Arvore] else [Nenhum]