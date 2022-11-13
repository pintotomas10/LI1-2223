module Tarefa2_2022li1g006_Spec where

import LI12223
import Tarefa2_2022li1g006
import Test.HUnit

testsT2 :: Test
testsT2 = test [test10,test11,test12,test13,test14,test15,test16,test17,test18,test19]
    
test10 = TestLabel "Testes Tarefa 2" $ test ["Teste 10" ~: Mapa 5 [(Estrada 1,[Nenhum,Nenhum,Carro,Nenhum,Nenhum]),(Relva,[Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Relva,[Arvore,Nenhum,Nenhum,Arvore,Arvore])]
 ~=? estendeMapa (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Relva, [Arvore,Nenhum,Nenhum,Arvore,Arvore])]) 4]

test11 = TestLabel "Testes Tarefa 2" $ test ["Teste 11" ~: Mapa 5 [(Relva,[Arvore,Arvore,Arvore,Nenhum,Nenhum]),(Relva,[Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Relva,[Arvore,Nenhum,Nenhum,Arvore,Arvore])] 
 ~=? estendeMapa (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Relva, [Arvore,Nenhum,Nenhum,Arvore,Arvore])]) 9]

test12 = TestLabel "Testes Tarefa 2" $ test ["Teste 12" ~: Mapa 5 [(Relva,[Arvore,Arvore,Arvore,Nenhum,Nenhum]),(Relva,[Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Rio 3,[Tronco,Tronco,Tronco,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Arvore,Arvore]),(Rio 3, [Tronco,Tronco,Tronco,Nenhum,Nenhum])]) 9]

test13 = TestLabel "Testes Tarefa 2" $ test ["Teste 13" ~: Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Arvore,Nenhum]),(Rio (-1),[Nenhum,Tronco,Tronco,Nenhum,Nenhum]),(Estrada 2,[Carro,Carro,Nenhum,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Rio (-1), [Nenhum,Tronco,Tronco,Nenhum,Nenhum]),(Estrada 2, [Carro,Carro,Nenhum,Nenhum,Nenhum])]) 6]

test14 = TestLabel "Testes Tarefa 2" $ test ["Teste 14" ~: Mapa 5 [(Rio 1,[Tronco,Tronco,Nenhum,Nenhum,Tronco]),(Estrada 3,[Carro,Carro,Nenhum,Carro,Nenhum]),(Relva,[Arvore,Arvore,Nenhum,Nenhum,Arvore])]
 ~=? estendeMapa (Mapa 5 [(Estrada 3, [Carro,Carro,Nenhum,Carro,Nenhum]),(Relva, [Arvore,Arvore,Nenhum,Nenhum,Arvore])]) 5]

test15 = TestLabel "Testes Tarefa 2" $ test ["Teste 15" ~: Mapa 5 [(Estrada 1,[Nenhum,Nenhum,Carro,Nenhum,Nenhum]),(Rio (-2),[Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Rio (-2), [Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]) 88]
test16 = TestLabel "Testes Tarefa 2" $ test ["Teste 16" ~: Mapa 5 [(Rio 2,[Nenhum,Nenhum,Nenhum,Tronco,Nenhum]),(Rio (-2),[Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Rio (-2), [Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]) 50]
test17 = TestLabel "Testes Tarefa 2" $ test ["Teste 17" ~: Mapa 5 [(Relva,[Arvore,Nenhum,Nenhum,Arvore,Nenhum]),(Rio (-2),[Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Rio (-2), [Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]) 15]
test18 = TestLabel "Testes Tarefa 2" $ test ["Teste 18" ~: Mapa 5 [(Estrada 1,[Nenhum,Carro,Carro,Nenhum,Nenhum]),(Rio (-2),[Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Rio (-2), [Tronco,Nenhum,Nenhum,Nenhum,Tronco]),(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum])]) 100]

test19 = TestLabel "Testes Tarefa 2" $ test ["Teste 19" ~: Mapa 5 [(Rio 1,[Tronco,Tronco,Nenhum,Nenhum,Tronco]),(Relva,[Arvore,Arvore,Arvore,Arvore,Nenhum]),(Rio 4,[Tronco,Nenhum,Nenhum,Nenhum,Nenhum])]
 ~=? estendeMapa (Mapa 5 [(Relva, [Arvore,Arvore,Arvore,Arvore,Nenhum]),(Rio 4, [Tronco,Nenhum,Nenhum,Nenhum,Nenhum])]) 77]

