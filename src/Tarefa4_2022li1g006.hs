{- |
Module      : Tarefa4_2022li1g006
Description : Determinar se o jogo terminou
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 4 do projeto de LI1 em 2022/23.
-}
module Tarefa4_2022li1g006 where

import LI12223

{- |

Para esta tarefa deveremos de implementar as seguintes condições:

jogoTerminou: função que verifica se o jogo terminou atraves de algumas restrições:

O jogador tem de estar debaixo de um carro, ou o jogador tem de estar na agua, ou o jogador tem de estar fora do mapa.

Para isso utiliza uma serie de funções auxiliares:

@
mapaValido (Mapa largura []) = True
jogoTerminou jogo = auxForaMapa jogo || auxAgua jogo || auxDebaixoCarro jogo
@

== Exemplos de utilização:

>>> jogoTerminou (Jogo (Jogador (2,2)) (Mapa 5 [(Relva, [Nenhum,Arvore,Arvore,Nenhum,Nenhum])]))
True
>>> jogoTerminou (Jogo (Jogador (0,0)) (Mapa 5 [(Relva, [Nenhum,Arvore,Arvore,Nenhum,Nenhum])]))
False

-}
jogoTerminou :: Jogo -> Bool
jogoTerminou jogo = auxForaMapa jogo || auxAgua jogo || auxDebaixoCarro jogo

-- |auxForaMapa: verifica se o jogador etá fora do mapa.
auxForaMapa :: Jogo -> Bool
auxForaMapa (Jogo (Jogador (a,b)) (Mapa l lista)) = (a >= l || a < 0) || (b >= length lista || b < 0)

-- |auxAgua: verifica se o jogador está num rio e na agua(ou seja em "Nenhum").
auxAgua :: Jogo -> Bool
auxAgua (Jogo (Jogador c) m) = converteCordenadas c m == Nenhum && aux c m
  where
    aux :: Coordenadas -> Mapa -> Bool
    aux (x,y) (Mapa _ l) = auxTerreno (posicaoLista y l)
      where
        auxTerreno :: (Terreno,[Obstaculo]) -> Bool
        auxTerreno (Rio _,_) = True
        auxTerreno _ = False

-- |auxDebaixoCarro: verifica se o jogador está debaixo de um carro.
auxDebaixoCarro :: Jogo -> Bool
auxDebaixoCarro (Jogo (Jogador c) m) = converteCordenadas c m == Carro

-- |converteCordenadas: converte as coordenadas do jogador no obstaculo que está.
converteCordenadas :: Coordenadas -> Mapa -> Obstaculo
converteCordenadas (a,b) (Mapa _ lista) = aux (posicaoLista (length lista - 1 - b) lista)
  where
    aux :: (Terreno,[Obstaculo]) -> Obstaculo
    aux (_,x) = posicaoLista a x

-- |posicaoLista: função que recebe a posiçao de um objeto numa certa lista e a lista, e devolve certo objeto.
posicaoLista :: Int -> [a] -> a
posicaoLista n (h:t) | n == 0 = h
                     | otherwise = posicaoLista (n-1) t