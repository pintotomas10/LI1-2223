module Tarefa3_2022li1g006_Spec where

import LI12223
import Tarefa3_2022li1g006
import Test.HUnit

testsT3 :: Test
testsT3 = test [test20,test21,test22,test23,test24,test25,test26]

test20 = TestLabel "Testes Tarefa 3" $ test ["Teste 20" ~: Jogo (Jogador (1,1)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])
 ~=? animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) Parado]
test21 = TestLabel "Testes Tarefa 3" $ test ["Teste 21" ~: Jogo (Jogador (1,0)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])
 ~=? animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) (Move Baixo)]
test22 = TestLabel "Testes Tarefa 3" $ test ["Teste 22" ~: Jogo (Jogador (2,1)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])
 ~=? animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) (Move Direita)]
test23 = TestLabel "Testes Tarefa 3" $ test ["Teste 23" ~: Jogo (Jogador (0,1)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])
 ~=? animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) (Move Esquerda)]
test24 = TestLabel "Testes Tarefa 3" $ test ["Teste 24" ~: Jogo (Jogador (1,1)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva,[Arvore,Nenhum,Nenhum,Nenhum,Arvore])])
 ~=? animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Arvore,Nenhum,Nenhum]),(Relva, [Arvore,Nenhum,Nenhum,Nenhum,Arvore])])) (Move Cima)]

test25 = TestLabel "Testes Tarefa 3" $ test ["Teste 25" ~: Jogo (Jogador (0,0)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Nenhum,Arvore,Arvore]),(Estrada (-1), [Carro,Carro,Nenhum,Nenhum,Nenhum])])
 ~=? animaJogo (Jogo (Jogador (0,0)) (Mapa 5 [(Relva, [Nenhum,Nenhum,Nenhum,Arvore,Arvore]),(Estrada (-1), [Carro,Carro,Nenhum,Nenhum,Nenhum])])) Parado]

test26 = TestLabel "Testes Tarefa 3" $ test ["Teste 26" ~: Jogo (Jogador (0,1)) (Mapa 5 [(Rio 1,[Nenhum,Tronco,Tronco,Tronco,Nenhum]),(Rio (-1), [Tronco,Tronco,Tronco,Nenhum,Nenhum])])
 ~=? animaJogo (Jogo (Jogador (1,1)) (Mapa 5 [(Rio 1, [Tronco,Tronco,Tronco,Nenhum,Nenhum]),(Rio (-1), [Tronco,Tronco,Tronco,Nenhum,Nenhum])])) Parado]
