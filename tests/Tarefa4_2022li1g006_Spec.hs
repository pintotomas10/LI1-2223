module Tarefa4_2022li1g006_Spec where

import LI12223
import Tarefa4_2022li1g006
import Test.HUnit

testsT4 :: Test
testsT4 = test [test27,test28,test29,test30,test31,test32,test33,test34,test35,test36,test37,test38]

test27 = TestLabel "Testes Tarefa 4" $ test ["Teste 27" ~: True ~=? jogoTerminou (Jogo (Jogador (2,2)) (Mapa 5 [(Relva, [Nenhum,Arvore,Arvore,Nenhum,Nenhum])]))]
test28 = TestLabel "Testes Tarefa 4" $ test ["Teste 28" ~: False ~=? jogoTerminou (Jogo (Jogador (0,0)) (Mapa 5 [(Relva, [Nenhum,Arvore,Arvore,Nenhum,Nenhum])]))]

test29 = TestLabel "Testes Tarefa 4" $ test ["Teste 29" ~: True ~=? jogoTerminou (Jogo (Jogador (0,0)) (Mapa 5 [(Rio 1, [Nenhum,Nenhum,Nenhum,Tronco,Tronco])]))]

test30 = TestLabel "Testes Tarefa 4" $ test ["Teste 30" ~: False ~=? jogoTerminou (Jogo (Jogador (0,0)) (Mapa 5 [(Rio 1, [Tronco,Tronco,Nenhum,Tronco,Nenhum])]))]

test31 = TestLabel "Testes Tarefa 4" $ test ["Teste 31" ~: True ~=? jogoTerminou (Jogo (Jogador (1,2)) (Mapa 5 [(Rio (-1), [Nenhum,Tronco,Tronco,Tronco,Nenhum]),(Relva, [Arvore,Arvore,Nenhum,Arvore,Nenhum])]))]

test32 = TestLabel "Testes Tarefa 4" $ test ["Teste 32" ~: False ~=? jogoTerminou (Jogo (Jogador (1,0)) (Mapa 5 [(Rio 1, [Tronco,Tronco,Nenhum,Tronco,Nenhum]),(Rio (-1), [Nenhum,Tronco,Tronco,Nenhum,Nenhum])]))]
test33 = TestLabel "Testes Tarefa 4" $ test ["Teste 33" ~: False ~=? jogoTerminou (Jogo (Jogador (1,1)) (Mapa 5 [(Rio 1, [Tronco,Tronco,Nenhum,Tronco,Nenhum]),(Rio (-1), [Nenhum,Tronco,Tronco,Nenhum,Nenhum])]))]
test34 = TestLabel "Testes Tarefa 4" $ test ["Teste 34" ~: True ~=? jogoTerminou (Jogo (Jogador (4,1)) (Mapa 5 [(Rio 1, [Tronco,Tronco,Nenhum,Tronco,Nenhum]),(Rio (-1), [Nenhum,Tronco,Tronco,Nenhum,Nenhum])]))]
test35 = TestLabel "Testes Tarefa 4" $ test ["Teste 35" ~: False ~=? jogoTerminou (Jogo (Jogador (4,1)) (Mapa 5 [(Rio 1, [Tronco,Tronco,Nenhum,Tronco,Tronco]),(Rio (-1), [Nenhum,Tronco,Tronco,Nenhum,Tronco])]))]

test36 = TestLabel "Testes Tarefa 4" $ test ["Teste 36" ~: False ~=? jogoTerminou (Jogo (Jogador (4,0)) (Mapa 5 [(Relva, [Arvore,Arvore,Arvore,Nenhum,Nenhum])]))]

test37 = TestLabel "Testes Tarefa 4" $ test ["Teste 37" ~: False ~=? jogoTerminou (Jogo (Jogador (4,0)) (Mapa 5 [(Estrada 3,[ Carro,Carro,Carro,Nenhum,Nenhum])]))]

test38 = TestLabel "Testes Tarefa 4" $ test ["Teste 38" ~: True ~=? jogoTerminou (Jogo (Jogador (2,0)) (Mapa 5 [(Estrada 3,[ Carro,Carro,Carro,Nenhum,Nenhum])]))]