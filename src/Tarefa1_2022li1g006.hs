{- |
Module      : Tarefa1_2022li1g006
Description : Validação de um mapa
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 1 do projeto de LI1 em 2022/23.
-}
module Tarefa1_2022li1g006 where

import LI12223

{- |

Para esta tarefa deveremos de implementar as seguintes condições:

mapaValido: Funcao que verifica se o nosso mapa é valido para as seguntes condições:

Os troncos deslizam apenas em 'Rio', os carros movimentam-se apenas em 'Estrada' e as árvores são um obstáculo fixo que não se move e apenas são possíveis em 'Relva'
Rios contíguos têm direções opostas.
Troncos no maximo 5 uni de comprimento.
Carros no maximo 3 uni de comprimento.
Em qualquer linha existe, no minimo, um “obstaculo” *Nenhum.* Ou seja, uma linha não pode ser composta exclusivamente por obstáculos, precisando de haver pelo menos um espaço livre.
O comprimento da lista de obstaculos de cada linha corresponde exatamente à largura do mapa.
Contiguamente, não devem existir mais do que 4 rios, nem 5 estradas ou relvas.

Para isso utiliza uma serie de funções auxiliares:

@
mapaValido (Mapa largura []) = True
mapaValido (Mapa largura ((terreno,obst):resto)) = auxObst terreno obst && auxRios terreno (fst(head resto)) && auxTronco terreno obst 0 && auxCarro terreno obst 0 && auxNenhum obst && auxComp largura obst && mapaValido (Mapa largura resto) && auxCont (Mapa largura ((terreno,obst):resto)) 0
@

== Exemplos de utilização:

>>> mapaValido (Mapa 5 [(Relva, [Arvore,Nenhum,Arvore,Nenhum,Arvore]),(Estrada (-1),[Nenhum,Nenhum,Nenhum,Carro,Carro]),(Relva,[Arvore,Nenhum,Nenhum,Arvore,Arvore])])
True
>>> mapaValido (Mapa 5 [(Rio 1, [Nenhum,Nenhum,Tronco,Tronco,Nenhum]),(Rio 2, [Nenhum,Tronco,Nenhum,Tronco,Nenhum]),(Relva, [Arvore,Arvore,Nenhum,Arvore,Arvore])])
False

-}
mapaValido :: Mapa -> Bool
mapaValido (Mapa largura []) = True
mapaValido (Mapa largura ((terreno,obst):resto)) = auxObst terreno obst && auxRios terreno (fst(head resto)) && auxTronco terreno obst 0 && auxCarro terreno obst 0 && auxNenhum obst && auxComp largura obst && mapaValido (Mapa largura resto) && auxCont (Mapa largura ((terreno,obst):resto)) 0


-- |auxObst: verificar se os troncos, carros e arvores movimentam-se nos seus respetivos sitios.
auxObst :: Terreno -> [Obstaculo] -> Bool
auxObst _ [] = True
auxObst (Rio a) (x:xs) = (x == Tronco || x == Nenhum) && auxObst (Rio a) xs 
auxObst (Estrada a) (x:xs) = (x == Carro || x == Nenhum) && auxObst (Estrada a) xs
auxObst Relva (x:xs) = (x == Arvore || x == Nenhum) && auxObst Relva xs


-- |auxRios: verifica se dois rios juntos têm direções opostas.
auxRios :: Terreno -> Terreno -> Bool
auxRios (Rio v) (Rio vs) = (v > 0 && vs < 0) || (v < 0 && vs > 0)
auxRios _ _ = True


-- |auxTronco: verifica se os troncos têm no maximo 5 uni de comprimento.
auxTronco :: Terreno -> [Obstaculo] -> Int -> Bool
auxTronco (Rio y) [] _ = True
auxTronco (Rio y) (x:xs) a | x == Tronco && a <= 5 = auxTronco (Rio y) xs (a+1)
                           | x == Tronco && a > 5 = False
                           | otherwise = auxTronco (Rio y) xs a
auxTronco _ _ _ = True


-- |auxNadar: verifica se numa lista é só composta por "nenhum"
auxNadar :: [Obstaculo] -> Bool
auxNadar [] = True
auxNadar (x:xs) | x == Nenhum = auxNadar xs
                | otherwise = False


-- |auxCarro: verifica se cada carro têm no maximo 3 uni de comprimento.
auxCarro :: Terreno -> [Obstaculo] -> Int -> Bool
auxCarro (Estrada y) [] _ = True
auxCarro (Estrada y) (x:xs) a | x == Carro && a <= 3 = auxCarro (Estrada y) xs (a+1)
                              | x == Carro && a > 3 = False
                              | otherwise = auxCarro (Estrada y) xs a
auxCarro _ _ _ = True


-- |auxNenhum: Verificar se em cada linha existe pelo menos um “Nenhum”.
auxNenhum :: [Obstaculo] -> Bool 
auxNenhum [] = False
auxNenhum (x:xs) | x == Nenhum = True
                 | otherwise = auxNenhum xs


-- |auxComp: verifica se a lista de obstaculos de cada linha corresponde à largura do mapa .
auxComp :: Largura -> [Obstaculo] -> Bool
auxComp x y = x == length y


-- |auxCont: verifica se não existem mais do que 4 rios, nem 5 estradas ou relvas.
auxCont :: Mapa -> Int -> Bool
auxCont (Mapa largura [_]) a = True
auxCont (Mapa largura ((Rio x,_):(Rio y,l):resto)) a | a == 3 = False
                                                     | otherwise = auxCont (Mapa largura ((Rio y,l):resto)) (a+1)
auxCont (Mapa largura ((Estrada x,_):(Estrada y,l):resto)) a | a >= 4 = False
                                                             | otherwise = auxCont (Mapa largura ((Estrada y,l):resto)) (a+1)
auxCont (Mapa largura ((Relva,_):(Relva,l):resto)) a | a >= 4 = False
                                                     | otherwise = auxCont (Mapa largura ((Relva,l):resto)) (a+1)
auxCont (Mapa largura (_:(terreno,l):resto)) a = auxCont (Mapa largura ((terreno,l):resto)) 0
