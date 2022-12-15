{- |
Module      : Tarefa6_2022li1g006
Description : Aplicação gráfica completa
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 6 do projeto de LI1 em 2022/23.
-}
module Main where

import LI12223

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game

import DataStruct
import Maps

type EstadoGloss =

win = InWindow "Crossy Road" (800,800)(0,0)
bkg = white

main = play
  win -- janela/fullscreen
  bkg -- cor de fundo
  50 -- quantas vezes por segundo deve chamar a função 'step'
  (PaC red (0,0) (SpecialKey KeyUnknown)) -- estado inicial
  drawWorld -- desenha estado
  handleEvent -- atualiza estao consoante evento
  step -- atualiza estado (tendo em conta o tempo que passou)-- quantas vezes por segundo deve chamar a função 'step'

data PositionAndColor = PaC im (Float,Float) Key 

type 

imagens :: IO Imagens
imagens = do
 relva <- loadBMP "relva.bmp"
 rio <- loadBMP "rio.bmp"
 estrada <- loadBMP "estrada.bmp"
 tronco <- loadBMP "tronco.bmp"
 arvore <- loadBMP "arvore.bmp"
 carro <- loadBMP "carro.bmp"
 galinha <- loadBMP "galinha.bmp"
 play dm






