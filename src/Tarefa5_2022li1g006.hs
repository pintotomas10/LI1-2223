{- |
Module      : Tarefa5_2022li1g006
Description : faz com que a  ́ultima linha do mapa desapareça, ao mesmo tempo que uma nova linha no topo do mapa seja criada. 
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 5 do projeto de LI1 em 2022/23.
-}
module Tarefa5_2022li1g006 where

import LI12223

import Tarefa2_2022li1g006

{- |

Para esta tarefa deveremos de implementar as seguintes condições:

deslizaJogo : função que, intuitivamente, faz com que a ultima linha do mapa desapareça, ao mesmo tempo que uma nova linha no topo do mapa seja criada. Mais concretamente:
1. A  ́ultima linha do mapa deve ser removida, enquanto que, por outro lado, uma nova linha deve ser adicionada ao topo do mapa. Em particular, o mapa resultante mantem o tamanho (i.e. comprimento) do mapa original.
2. A coordenada y do jogador deve ser aumentada (em 1 unidade), reflectindo assim o efeito de que o jogador “ficou para tras”.

@
deslizaJogo a (Jogo (Jogador (x,y))(Mapa l ((t,o):r))) = Jogo (Jogador (x,y + 1)) (estendeMapa (Mapa l ((t,o): init r)) a) 
@

== Exemplos de utilização:

>>> deslizaJogo 44 (Jogo (Jogador (1,2))(Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Arvore,Nenhum]),(Rio 1,[Tronco,Tronco,Nenhum,Nenhum,Tronco])]))
Jogo (Jogador (1,3)) (Mapa 5 [(Rio 1,[Nenhum,Tronco,Tronco,Nenhum,Nenhum]),(Relva,[Nenhum,Nenhum,Arvore,Arvore,Nenhum])])
>>> deslizaJogo 78 (Jogo (Jogador (3,3))(Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Arvore,Nenhum]),(Rio 1,[Tronco,Tronco,Nenhum,Nenhum,Tronco])]))
Jogo (Jogador (3,4)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Nenhum,Arvore,Nenhum]),(Relva,[Nenhum,Nenhum,Arvore,Arvore,Nenhum])])

-}
deslizaJogo :: Int -> Jogo -> Jogo
deslizaJogo a (Jogo (Jogador (x,y))(Mapa l ((t,o):r))) = Jogo (Jogador (x,y + 1)) (estendeMapa (Mapa l ((t,o): init r)) a) 

