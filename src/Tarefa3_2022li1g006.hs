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

Para esta tarefa deveremos de implementar as seguintes condições:

animaJogo: função que movimenta os obstáculos do terreno e o jogador de acordo com a jogada dada. Exitem no entanto algumas restrições:

Numa estrada ou rio com velocidade v, os obstáculos devem mover-se |v| unidades na direçcão determinada.
As jogadas Move Cima, Move Baixo, etc. fazem com que o jogador se mova 1 unidade para cima, baixo, etc, respectivamente.
Mesmo quando o jogador não efectua qualquer movimento (i.e. a sua jogada é Parado), se o personagem se encontrar em cima de um tronco, o jogador acompanha o movimento tronco.
O jogador não consegue escapar do mapa atrav´es dos seus movimentos. Por exemplo, se o jogador se encontrar na linha de topo do mapa, então mover-se para cima não tem qualquer efeito, uma vez que já se encontra no limite do mapa.
Ao deslocar os obstáculos de uma linha, lembre-se que estes, assim que desaparecerem por um dos lados do mapa, devem reaparecer no lado oposto.

Para isso utiliza uma serie de funções auxiliares:

@
animaJogo (Jogo (Jogador c) (Mapa l lista)) jogada = Jogo (movimentar (Jogador c) jogada (Mapa l lista)) (Mapa l (andarJogoLista lista))
@

== Exemplos de utilização:

>>> animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) Parado
Jogo (Jogador (1,1)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])
>>> animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) (Move Cima)
Jogo (Jogador (1,1)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])

-}
animaJogo :: Jogo -> Jogada -> Jogo
animaJogo (Jogo (Jogador c) (Mapa l lista)) Parado = Jogo (Jogador c) (Mapa l (andarJogoLista lista))
animaJogo (Jogo (Jogador c) (Mapa l lista)) jogada = Jogo (movimentar (Jogador c) jogada (Mapa l lista)) (Mapa l (andarJogoLista lista))

-- |andarJogoLista: função auxiliar que ajuda na recursão da função animaJogo.
andarJogoLista :: [(Terreno,[Obstaculo])] -> [(Terreno,[Obstaculo])]
andarJogoLista [] = []
andarJogoLista ((x,y):xs) = (x,andarJogo x y) : andarJogoLista xs

{- | 
andarJogo: faz os obstaculos de cada terreno movimentarem-se na linha de acordo com a velocidade.
Caso o terreno seja "Relva" então os "obstáculos" ficam iguais.
-}
andarJogo :: Terreno -> [Obstaculo] -> [Obstaculo]
andarJogo (Rio v) l = andarLista v l
andarJogo (Estrada v) l = andarLista v l
andarJogo Relva l = l

-- |dropReverse: remove os 'a' ultimos elementos de uma lista
dropReverse :: Int -> [a] -> [a]
dropReverse a l | a == 0 = l
                | otherwise = dropReverse (a-1) (init l)

-- |andarLista: faz os obstaculos movimentarem-se na linha de acordo com a velocidade.
andarLista :: Velocidade -> [Obstaculo] -> [Obstaculo]
andarLista 0 l = []
andarLista v l = andarListaAux (v-1) (init l) ++ [last l] ++ dropReverse v l
 where
  andarListaAux :: Velocidade -> [Obstaculo] -> [Obstaculo]
  andarListaAux 0 l = []
  andarListaAux v l = andarListaAux (v-1) (init l) ++ [last l]

{- |
movimentar:recebe a posição inicial do jogador e de acordo com a jogada dada dá a posição final do jogador.

Caso a jogada seja "parado" então iremos preisar de verificar se o jogador está num tronco ou não:

@
movimentar (Jogador (x,y)) Parado (Mapa l lista) | converteCordenadas (x,y) (Mapa l lista) == Tronco = moveJogador (x,y) (posicaoLista y lista)
                                                 | otherwise = Jogador (x,y)
   where
    moveJogador :: Coordenadas -> (Terreno,[Obstaculo]) -> Jogador
    moveJogador (x,y) (Rio v,obst) | (x+v) >= length obst = Jogador (v - abs(x - length obst),y)
                                   | otherwise = Jogador (x+v,y)
@

Caso a jogada não seja "parado" então teremos de mover o jogador e verificar se este não esta no limite do mapa:

@
movimentar (Jogador (x,y)) (Move Cima) (Mapa l lista) | (length lista - 1) == y = Jogador (x,y)
                                                      | otherwise = Jogador (x,y+1)
movimentar (Jogador (x,y)) (Move Baixo) (Mapa l lista) | y == 0 = Jogador (x,y)
                                                       | otherwise = Jogador (x,y-1)
movimentar (Jogador (x,y)) (Move Esquerda) (Mapa l lista) | x == 0 = Jogador (x,y)
                                                          | otherwise = Jogador (x-1,y)
movimentar (Jogador (x,y)) (Move Direita) (Mapa l lista) | x == l - 1 = Jogador (x,y)
                                                         | otherwise = Jogador (x+1,y)
@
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
