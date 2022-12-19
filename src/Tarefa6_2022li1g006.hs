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

jogoInicial :: Jogo 
jogoInicial = undefined

drawWorld :: Jogo -> [Picture] -> [Picture]
drawWorld (Jogo (Jogador c) (Mapa l lista)) tipos = drawMapa (Mapa l lista) tipos

drawMapa :: Mapa -> Float -> Float -> [Picture] -> [Picture]
drawMapa (Mapa l ((t,o):r)) x y tipos = (drawTerreno (t,o) x y tipos) : (drawMapa r (x+150) (y-90) tipos)
drawMapa _ _ _ _ = []

drawTerreno :: Terreno -> Float -> Float -> [Picture] -> Picture 


handleEvent :: Event -> Jogo -> Jogo
handleEvent _ s = s

step :: Float -> Jogo -> Jogo
step n j = j

-- * Estado Gloss

type EstadoGloss = (Jogo,[Picture])

jogoGlossInicial :: Picture -> EstadoGloss
jogoGlossInicial bola = (jogoInicial,bola)

drawWorldGloss :: EstadoGloss -> Picture
drawWorldGloss (j,li) =drawWorld j tipos
                    where tipos = escolheEntreTipos 0 5 

escolheEntreTipos :: Int -> Int -> [a] -> [a]
escolheEntreTipos 0 f l = take (f+1) l
escolheEntreTipos t f (h:t) = escolheEntreTipos (i-1) (f-1) t
escolheEntreTipos _ _ _ = []

handleEventGloss :: Event -> EstadoGloss -> EstadoGloss
handleEventGloss ev (j,li) = (handleEvent ev j,li)

stepGloss :: Float -> EstadoGloss -> EstadoGloss
stepGloss t (j,li) = (step t j,li)

win :: Display
win = FullScreen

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
         (jogoGlossInicial [relva,rio,estrada,tronco,arvore,carro])      -- estado inicial
         drawWorldGloss                                                  -- desenha estado
         handleEventGloss                                                -- atualiza estao consoante evento
         stepGloss                                                       -- atualiza estado (tendo em conta o tempo que passou)








