module Tarefa1_2022li1g006_Spec where

import LI12223
import Tarefa1_2022li1g006
import Test.HUnit

testsT1 :: Test
testsT1 = test [test1,test2,test3,test4,test5,test6,test7,test8,test9]


test1 = TestLabel "Testes Tarefa 1" $ test ["Teste 1" ~: True ~=? mapaValido (Mapa 5 [(Relva, [Arvore,Nenhum,Arvore,Nenhum,Arvore]),(Estrada (-1),[Nenhum,Nenhum,Nenhum,Carro,Carro]),(Relva,[Arvore,Nenhum,Nenhum,Arvore,Arvore])])]
test2 = TestLabel "Testes Tarefa 1" $ test ["Teste 2" ~: True ~=? mapaValido (Mapa 5 [(Rio 2, [Nenhum,Nenhum,Tronco,Tronco,Nenhum]),(Rio (-1), [Tronco,Tronco,Nenhum,Tronco,Tronco]),(Relva, [Nenhum,Nenhum,Arvore,Arvore,Nenhum])])]
test3 = TestLabel "Testes Tarefa 1" $ test ["Teste 3" ~: True ~=? mapaValido (Mapa 5 [(Estrada 2, [Nenhum,Carro,Carro,Nenhum,Nenhum]),(Estrada (-2),[Nenhum,Nenhum,Nenhum,Carro,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Arvore,Nenhum])])]
test4 = TestLabel "Testes Tarefa 1" $ test ["Teste 4" ~: False ~=? mapaValido (Mapa 5 [(Rio 1, [Nenhum,Nenhum,Tronco,Tronco,Nenhum]),(Rio 2, [Nenhum,Tronco,Nenhum,Tronco,Nenhum]),(Relva, [Arvore,Arvore,Nenhum,Arvore,Arvore])])]
test5 = TestLabel "Testes Tarefa 1" $ test ["Teste 5" ~: False ~=? mapaValido (Mapa 5 [(Relva, [Arvore,Arvore,Arvore,Arvore,Arvore])])]
test6 = TestLabel "Testes Tarefa 1" $ test ["Teste 6" ~: False ~=? mapaValido (Mapa 4 [(Estrada (-2), [Carro,Carro,Carro,Nenhum]),(Estrada 2, [Nenhum,Carro,Nenhum,Nenhum]),(Estrada 1, [Carro,Nenhum,Carro,Nenhum]),(Estrada (-1), [Carro,Nenhum,Nenhum,Carro]),(Estrada 3, [Nenhum,Nenhum,Nenhum,Carro]),(Estrada (-3), [Nenhum,Nenhum,Carro,Carro])])] 
test7 = TestLabel "Testes Tarefa 1" $ test ["Teste 7" ~: False ~=? mapaValido (Mapa 3 [(Estrada 2, [Nenhum,Tronco,Nenhum]),(Relva, [Tronco,Nenhum,Nenhum])])]
test8 = TestLabel "Testes Tarefa 1" $ test ["Teste 8" ~: False ~=? mapaValido (Mapa 3 [(Rio 1, [Nenhum,Nenhum,Carro]),(Relva, [Nenhum,Carro,Nenhum])])]
test9 = TestLabel "Testes Tarefa 1" $ test ["Teste 9" ~: False ~=? mapaValido (Mapa 3 [(Estrada 2, [Arvore,Nenhum,Nenhum]),(Rio 2, [Nenhum,Arvore,Arvore])])]


