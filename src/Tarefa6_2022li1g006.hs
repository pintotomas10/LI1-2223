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

win = InWindow "Jogo" (800,800)(0,0)


main :: IO ()
main = do
    relva <- loadBMP "relva.bmp"
    rio <- loadBMP "rio.bmp"
    estrada <- loadBMP "estrada.bmp"
    tronco <- loadBMP "tronco.bmp"
    arvore <- loadBMP "arvore.bmp"
    carro <- loadBMP "carro.bmp"
    galinha <- loadBMP "galinha.bmp"
    play win                                                             -- janela/fullscreen
         white                                                           -- cor de fundo
         150                                                             -- frame rate
         (Pos (Jogo (Jogador (0,0)) (Mapa 2 [(Relva,[Nenhum,Nenhum]),(Estrada 1,[Nenhum,Nenhum]),(Relva,[Nenhum,Arvore])])) (SpecialKey KeyUnknown) galinha)    -- estado inicial
         drawWorldGloss                                                  -- desenha estado
         handleEventGloss                                                -- atualiza estao consoante evento
         stepGloss                                                       -- atualiza estado (tendo em conta o tempo que passou)

-- * Estado Gloss 
data Pos = Pos Jogo Key Picture
type World = Pos

drawWorldGloss :: World -> Picture
drawWorldGloss (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) _ image) = Translate x y $ image

handleEventGloss :: Event -> World -> World
handleEventGloss (EventKey (SpecialKey KeyUp) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUp) image)
handleEventGloss (EventKey (SpecialKey KeyUp) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss (EventKey (SpecialKey KeyDown) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyDown) image)
handleEventGloss (EventKey (SpecialKey KeyDown) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss (EventKey (SpecialKey KeyRight) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyRight) image)
handleEventGloss (EventKey (SpecialKey KeyRight) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss (EventKey (SpecialKey KeyLeft) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyLeft) image)
handleEventGloss (EventKey (SpecialKey KeyLeft) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image)=  (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss event jogo = jogo

stepGloss :: Float -> World -> World
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUp) image) = (Pos (Jogo (Jogador (x,y+1)) (Mapa l lista)) (SpecialKey KeyUp) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyDown) image) = (Pos (Jogo (Jogador (x,y-1)) (Mapa l lista)) (SpecialKey KeyDown) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyRight) image) = (Pos (Jogo (Jogador (x+1,y)) (Mapa l lista)) (SpecialKey KeyRight) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyLeft) image) = (Pos (Jogo (Jogador (x-1,y)) (Mapa l lista)) (SpecialKey KeyLeft) image)
stepGloss t world = world









