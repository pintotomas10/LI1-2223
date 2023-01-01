{- |
Module      : Tarefa6_2022li1g006
Description : Aplicação gráfica completa
Copyright   : Rafael Lopes Seara <a104094@alunos.uminho.pt>
              Tomás Pinto <a104448@alunos.uminho.pt>

Módulo para a realização da Tarefa 6 do projeto de LI1 em 2022/23.
-}
module Main where

import LI12223
import Tarefa2_2022li1g006
import Tarefa3_2022li1g006
import Tarefa4_2022li1g006

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import System.Exit
import System.Random
import System.IO.Unsafe

win = InWindow "Jogo" (1000,1000)(0,0)


main :: IO ()
main = do
    relva <- loadBMP "relva.bmp"
    rio <- loadBMP "rio.bmp"
    estrada <- loadBMP "estrada.bmp"
    tronco <- loadBMP "tronco.bmp"
    arvore <- loadBMP "arvore.bmp"
    carro <- loadBMP "carro.bmp"
    galinha <- loadBMP "galinha.bmp"
    play win                                                                                                                             -- janela/fullscreen
         white                                                                                                                           -- cor de fundo
         1                                                                                                                              -- frame rate
         (Pos (Jogo (Jogador (0,0)) (Mapa 5 [(Relva,[Nenhum,Nenhum,Nenhum,Arvore,Nenhum]),
                                             (Estrada 1,[Nenhum,Nenhum,Carro,Carro,Nenhum]),
                                             (Relva,[Nenhum,Arvore,Nenhum,Nenhum,Arvore]),
                                             (Rio 1,[Tronco,Tronco,Nenhum,Tronco,Nenhum]),
                                             (Relva,[Nenhum,Arvore,Nenhum,Arvore,Nenhum])])) (SpecialKey KeyUnknown) galinha)            -- estado inicial
         drawWorldGloss                                                                                                                  -- desenha estado
         handleEventGloss                                                                                                                -- atualiza estao consoante evento
         stepGloss                                                                                                                       -- atualiza estado (tendo em conta o tempo que passou)


-- Estado Gloss 
data Pos = Pos Jogo Key Picture
type World = Pos

arvore2 :: Picture 
arvore2 = Color chartreuse (circleSolid 100)

carro2 :: Picture
carro2 = Color yellow (rectangleSolid 150 100)

tronco2 :: Picture
tronco2 = Color orange (rectangleSolid 150 100)

relva2 :: Picture
relva2 =  Color green (rectangleSolid 1000 200)

rio2 :: Picture
rio2 = Color blue (rectangleSolid 1000 200)

estrada2 :: Picture
estrada2 = Color black (rectangleSolid 1000 200)

drawWorldGloss :: World -> Picture
drawWorldGloss (Pos (Jogo (Jogador (x,y)) (Mapa l list)) _ image) = Pictures [Pictures (oQueE list 0), Pictures (qualObstaculo list 0), Translate x y $ scale 0.18 0.18 image]

oQueE :: [(Terreno,[Obstaculo])] -> Int -> [Picture]
oQueE ((Relva,(h:hs)):r) a | a == 4 = [Translate (0) (-400) $ relva2]
                           | a == 3 = [Translate (0) (-200) $ relva2] ++ oQueE r (a+1)
                           | a == 2 = [Translate (0) (0) $ relva2] ++ oQueE r (a+1)
                           | a == 1 = [Translate (0) (200) $ relva2] ++ oQueE r (a+1)
                           | a == 0 = [Translate (0) (400) $ relva2] ++ oQueE r (a+1)
oQueE (((Rio v),(h:hs)):r) a | a == 4 = [Translate (0) (-400) $ rio2]
                             | a == 3 = [Translate (0) (-200) $ rio2] ++ oQueE r (a+1)
                             | a == 2 = [Translate (0) (0) $ rio2] ++ oQueE r (a+1)
                             | a == 1 = [Translate (0) (200) $ rio2] ++ oQueE r (a+1)
                             | a == 0 = [Translate (0) (400) $ rio2] ++ oQueE r (a+1)
oQueE (((Estrada v),(h:hs)):r) a | a == 4 = [Translate (0) (-400) $ estrada2] 
                                 | a == 3 = [Translate (0) (-200) $ estrada2] ++ oQueE r (a+1)
                                 | a == 2 = [Translate (0) (0) $ estrada2] ++ oQueE r (a+1)
                                 | a == 1 = [Translate (0) (200) $ estrada2] ++ oQueE r (a+1)
                                 | a == 0 = [Translate (0) (400) $ estrada2] ++ oQueE r (a+1)

qualObstaculo :: [(Terreno,[Obstaculo])] -> Int -> [Picture]
qualObstaculo ((_,obs):r) a | a == 4 = (auxQualObstaculo obs (-400) 0)
                            | a == 3 = (auxQualObstaculo obs (-200) 0) ++ qualObstaculo r (a+1)
                            | a == 2 = (auxQualObstaculo obs 0 0) ++ qualObstaculo r (a+1)
                            | a == 1 = (auxQualObstaculo obs (200) 0) ++ qualObstaculo r (a+1)
                            | a == 0 = (auxQualObstaculo obs (400) 0) ++ qualObstaculo r (a+1)

auxQualObstaculo :: [Obstaculo] -> Float -> Int -> [Picture]
auxQualObstaculo (Nenhum:xs) y a | a == 4 = []
                                 | otherwise = auxQualObstaculo xs y (a+1)
auxQualObstaculo (x:xs) y a | a == 4 = [Translate (400) y $ (auxObst x)]
                            | a == 3 = [Translate (200) y $ (auxObst x)] ++ auxQualObstaculo xs y (a+1)
                            | a == 2 = [Translate 0 y $ (auxObst x)] ++ auxQualObstaculo xs y (a+1)
                            | a == 1 = [Translate (-200) y $ (auxObst x)] ++ auxQualObstaculo xs y (a+1)
                            | a == 0 = [Translate (-400) y $ (auxObst x)] ++ auxQualObstaculo xs y (a+1)

auxObst :: Obstaculo -> Picture
auxObst Arvore = arvore2
auxObst Carro = carro2
auxObst Tronco = tronco2


handleEventGloss :: Event -> World -> World
handleEventGloss (EventKey (SpecialKey KeyUp) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) | y < 0 = (Pos (Jogo (Jogador (x,y+200)) (Mapa l lista)) (SpecialKey KeyUp) image)
                                                                                                            | y == 0 = (Pos (Jogo (Jogador (x,y)) (estendeMapa (Mapa l lista) (drawInt 1 100))) (SpecialKey KeyUp) image)
                                                                                                            | otherwise = (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)
handleEventGloss (EventKey (SpecialKey KeyUp) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss (EventKey (SpecialKey KeyDown) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = if y > -380 then (Pos (Jogo (Jogador (x,y-200)) (Mapa l lista)) (SpecialKey KeyDown) image)
                                                                                                                else (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)
handleEventGloss (EventKey (SpecialKey KeyDown) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss (EventKey (SpecialKey KeyRight) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = if x < 400 then (Pos (Jogo (Jogador (x+200,y)) (Mapa l lista)) (SpecialKey KeyRight) image)
                                                                                                                 else (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)
handleEventGloss (EventKey (SpecialKey KeyRight) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

handleEventGloss (EventKey (SpecialKey KeyLeft) Down _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = if x > -400 then (Pos (Jogo (Jogador (x-200,y)) (Mapa l lista)) (SpecialKey KeyLeft) image)
                                                                                                                else (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)
handleEventGloss (EventKey (SpecialKey KeyLeft) Up _ _) (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) k image) = (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image)

--handleEventGloss event (Pos (Jogo (Jogador (x,y)) mapa) k image) | jogoTerminou (Jogo (Jogador (converterCordenadaGloss x,converterCordenadaGloss y)) mapa) = error "Perdeu"

handleEventGloss event jogo = jogo


stepGloss :: Float -> World -> World
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUp) image) | jogoTerminou (Jogo (Jogador (converterCordenadaGloss x,converterCordenadaGloss y)) (Mapa l (lista))) = error "Perdeu"
                                                                                 | otherwise = (Pos (Jogo (Jogador (x,y)) (Mapa l (andarJogoLista lista))) (SpecialKey KeyUp) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyDown) image) | jogoTerminou (Jogo (Jogador (converterCordenadaGloss x,converterCordenadaGloss y)) (Mapa l (lista))) = error "Perdeu"
                                                                                   | otherwise = (Pos (Jogo (Jogador (x,y)) (Mapa l (andarJogoLista lista))) (SpecialKey KeyDown) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyRight) image) | jogoTerminou (Jogo (Jogador (converterCordenadaGloss x,converterCordenadaGloss y)) (Mapa l (lista))) = error "Perdeu" 
                                                                                    | otherwise = (Pos (Jogo (Jogador (x,y)) (Mapa l (andarJogoLista lista))) (SpecialKey KeyRight) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyLeft) image) | jogoTerminou (Jogo (Jogador (converterCordenadaGloss x,converterCordenadaGloss y)) (Mapa l (lista))) = error "Perdeu" 
                                                                                   | otherwise = (Pos (Jogo (Jogador (x,y)) (Mapa l (andarJogoLista lista))) (SpecialKey KeyLeft) image)
stepGloss t (Pos (Jogo (Jogador (x,y)) (Mapa l lista)) (SpecialKey KeyUnknown) image) | jogoTerminou (Jogo (Jogador (converterCordenadaGloss x,converterCordenadaGloss y)) (Mapa l (lista))) = error "Perdeu"
                                                                                      | otherwise = (Pos (Jogo (Jogador (x,y)) (Mapa l (andarJogoLista lista))) (SpecialKey KeyUnknown) image)
stepGloss t world = world


converterCordenadaGloss :: Float -> Float
converterCordenadaGloss (-400) = 0
converterCordenadaGloss (-200) = 1
converterCordenadaGloss 0 = 2
converterCordenadaGloss 200 = 3
converterCordenadaGloss 400 = 4

pickRandom :: Int -> Int -> IO Int
pickRandom x y = do
  gen <- newStdGen
  let (result, _) = randomR (x, y) gen
  return result

drawInt :: Int -> Int -> Int
drawInt x y = num
  where
    num = unsafePerformIO (pickRandom x y)