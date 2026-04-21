{-|
Module      : Main
Description : Atualização dos estados do jogo.
Copyright   : Guilherme Fidalgo Afonso <a106810@alunos.uminho.pt>
              Diogo Malheiro Pais <a107368@alunos.uminho.pt>

Módulo Main de LI1 em 2023/24.
-}
module Main where

import LI12324
import Mapa 
import Tarefa1 
import Tarefa2
import Tarefa3
import Tarefa4
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import Data.Maybe 
import Graphics.Gloss.Interface.IO.Game (playIO)
import GHC.Float.RealFracMethods (floorFloatInt)
import System.Random

data Menu 
  = Opcoes Opcao
  | DentroJogo
  | PerdeuJogo
  | VenceuJogo


data Opcao 
  = Jogar
  | Sair

type Score = Int

type Estado = (Jogo, Menu, Score, Imagens, Tempo)



pontos1 :: Estado -> Estado 
pontos1 (jogo@Jogo {jogador = Personagem {LI12324.pontos = x}}, y ,z , pts,  w) = (jogo, y, x , pts, w)

janela :: Display 
janela = InWindow  
  "Macaco Malvado" 
  (1200, 1200)           
  (600,70)     

corFundo :: Color
corFundo = black     
fr :: Int
fr = 60


tempo :: Float -> Estado -> IO Estado
tempo t (jogo@Jogo {jogador = per@Personagem{emEscada = x}}, estadoJogo, score, imgs, temp) = do
    case estadoJogo of
        DentroJogo -> do
            if not x
                then return $ aplicaGravidade (atualiza [] Nothing jogo{jogador = colisoesEscada mapa1 per}, DentroJogo, score, imgs, temp + 1)
                else return (atualiza [] Nothing jogo{jogador = colisoesEscada mapa1 per}, DentroJogo, score, imgs, temp + 1)
        PerdeuJogo -> do
            return (jogo, PerdeuJogo, score, imgs, temp)
        VenceuJogo -> do
            return (jogo, VenceuJogo, score, imgs, temp)
        Opcoes Jogar -> do
            return (jogo, Opcoes Jogar, score, imgs, temp)
        Opcoes Sair -> do
            return (jogo, Opcoes Sair, score, imgs, temp)

desenharEstado :: Estado -> IO Picture
desenharEstado (_, PerdeuJogo, score,imgs, _)  =
    return $ Pictures
        [ translate (-200) 100 $ scale 0.5 0.5 $ Color white $ text "Você Perdeu!"
        , translate (-200) 0 $ scale 0.25 0.25 $ Color white $ text ("Score Final: " ++ show score)
        , translate (-200) (-100) $ scale 0.25 0.25 $ Color white $ text "Pressione Esc para sair"
        ]
desenharEstado (_, VenceuJogo, score,imgs, _)  = 
   return $  Pictures
     [ translate (-200) 100 $ scale 0.5 0.5 $ Color white $ text "Ganhaste!!!"
     , translate (-200) 0 $ scale 0.25 0.25 $ Color white $ text ("Pontuacao: " ++ show score)
     , translate (-200) (-100) $ scale 0.25 0.25 $ Color white $ text "Pressione Esc para sair"
     ]      
desenharEstado (_, Opcoes Jogar, _,imgs, _) =
    return $  Pictures
        [ translate (-300) 50 $ scale 0.5 0.5 $ Color red $ text "Macaco Malvado II"
        , translate (-70) (-50) $ scale 0.25 0.25 $ Color (makeColorI 255 215 0 255) $ text "Jogar"
        , translate (-70) (-150) $ scale 0.25 0.25 $ Color white $ text "Sair"
        ]
desenharEstado (_, Opcoes Sair, _,imgs, _)  =
  return $  Pictures
        [ translate (-300) 50 $ scale 0.5 0.5 $ Color red $ text "Macaco Malvado II"
        , translate (-70) (-50) $ scale 0.25 0.25 $ Color white $ text "Jogar"
        , translate (-70) (-150) $ scale 0.25 0.25 $ Color (makeColorI 255 215 0 255) $ text "Sair"
        ]
desenharEstado (jogo, DentroJogo, ponts,imgs, temp)   =  return $ Pictures [desenharjogo jogo imgs, translate (-200) 250 $ scale 0.25 0.25 $ Color white $ text ("Pontuacao: " ++ show ponts)]
    


desenharjogo :: Jogo -> Imagens -> Picture
desenharjogo Jogo {mapa = mapa3@(Mapa (pos, dir) (x1, y1) mapa1), jogador = jog, inimigos = eni, colecionaveis = col} imgs =
    Pictures [desenhamapa mapa3 imgs, desenhapersonagem jog imgs, Pictures (map (`desenhapersonagem` imgs) eni), Pictures (map (`desenharColecionaveis` imgs) col), desenhaEstrela imgs (x1, y1)]

moverPersonagem :: Personagem -> Personagem
moverPersonagem per@Personagem { posicao = (x1, y1), velocidade = (vx, vy) } =
    per { posicao = (x1 + (5 * vx), y1 + (1 * vy) ) }

desenhamapa :: Mapa -> Imagens -> Picture
desenhamapa (Mapa ((x,y),z) (x1,y1) map1) imgs = Pictures [mapa2 imgs, desenhaEstrela  imgs (x1,y1)]

desenhapersonagem :: Personagem -> Imagens -> Picture
desenhapersonagem (Personagem {tipo = Jogador , posicao = (x,y), tamanho = (larg,alt),direcao = Oeste, aplicaDano = (False, bool)}) imgs = 
   Translate (realToFrac x) (realToFrac y) $  getImagem Jogador1o imgs
desenhapersonagem (Personagem {tipo = Jogador , posicao = (x,y), tamanho = (larg,alt),direcao = Oeste, aplicaDano = (True, bool)}) imgs = 
   Translate (realToFrac x) (realToFrac y) $  getImagem Jogadorarmao   imgs
desenhapersonagem (Personagem {tipo = Jogador , posicao = (x,y), tamanho = (larg,alt),direcao = Este, aplicaDano = (False,bool)}) imgs = 
   Translate (realToFrac x) (realToFrac y) $  getImagem Jogador1e  imgs
desenhapersonagem (Personagem {tipo = Jogador , posicao = (x,y), tamanho = (larg,alt),direcao = Este, aplicaDano = (True,bool)}) imgs = 
   Translate (realToFrac x) (realToFrac y) $  getImagem Jogadorarmae  imgs
desenhapersonagem (Personagem {tipo = Jogador , posicao = (x,y), tamanho = (larg,alt)}) imgs = 
   Translate (realToFrac x) (realToFrac y) $  getImagem Jogador1e  imgs
desenhapersonagem (Personagem {tipo = MacacoMalvado , posicao = (x,y), tamanho = (larg,alt)}) imgs = 
   Translate (realToFrac x) (realToFrac y)  $ getImagem Macaco imgs
desenhapersonagem (Personagem { posicao = (x,y),vida= v, tamanho = (larg,alt)}) imgs = if v>0
   then  Translate (realToFrac x) (realToFrac y) $ Scale 0.7 0.7 $ getImagem Fantasma1 imgs
   else blank

aplicaGravidade :: Estado -> Estado
aplicaGravidade jogo@(jogo1@Jogo{jogador = jogador1}, menu, score,  imgs,  t) =
    (jogo1{ jogador = aplicarGravidadeAoPersonagem mapa3 jogador1 } , menu, score, imgs, t)

mudarMenu :: Event -> Estado -> Estado
mudarMenu (EventKey (SpecialKey KeyEnter) Down _ _) (jogo, Opcoes Jogar, score,imgs, tempo) = (jogo, DentroJogo, score,imgs, tempo)
mudarMenu (EventKey (SpecialKey KeyUp) Down _ _) (jogo, Opcoes Jogar, score,imgs, tempo) = (jogo, Opcoes Sair, score,imgs, tempo)
mudarMenu (EventKey (SpecialKey KeyDown) Down _ _) (jogo, Opcoes Jogar, score,imgs, tempo) = (jogo, Opcoes Sair, score,imgs, tempo)
mudarMenu (EventKey (SpecialKey KeyEnter) Down _ _) (jogo, Opcoes Sair, _,imgs, _) = error "Fim de Jogo"
mudarMenu (EventKey (SpecialKey KeyUp) Down _ _) (jogo, Opcoes Sair, score,imgs, tempo) = (jogo, Opcoes Jogar, score,imgs, tempo)
mudarMenu (EventKey (SpecialKey KeyDown) Down _ _) (jogo, Opcoes Sair, score,imgs, tempo) = (jogo, Opcoes Jogar, score,imgs, tempo)
mudarMenu _ estado = estado


estadoInicial :: Jogo
estadoInicial = Jogo {mapa = mapa3, jogador = jogadorper, inimigos = eni, colecionaveis = col}
    
estadoInicialMenu ::  Imagens -> Estado
estadoInicialMenu imgs = 
  (estadoInicial, Opcoes Jogar, 0, imgs ,  0)


novoEstado :: Event -> Estado -> IO Estado
novoEstado evento e@(jogo, Opcoes Jogar, score, imgs, tempo) =return $  mudarMenu evento e
novoEstado evento e@(jogo, Opcoes Sair, score, imgs, tempo) =return $  mudarMenu evento e
novoEstado _ estado@(jogo@Jogo {jogador = Personagem{posicao = (-200,y)} },DentroJogo, score, imgs, tempo) 
   | y >= 50 = return $ pontos1 (jogo, VenceuJogo, score, imgs, tempo)
   | otherwise = return $ pontos1 estado
novoEstado _ (jogo@Jogo{jogador = Personagem{vida=0}}, DentroJogo, score, imgs, tempo) = return $ pontos1 (jogo, PerdeuJogo, score, imgs, tempo)
novoEstado (EventKey (SpecialKey KeyRight) Down _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just AndarDireita) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyLeft) Down _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just AndarEsquerda) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyUp) Down _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just Subir) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyDown) Down _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just Descer) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeySpace) Down _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just Saltar) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyRight) Up _ _) (jogo, DentroJogo, score, imgs, tempo) =return $  pontos1 (atualiza [] (Just Parar) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyLeft) Up _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just Parar) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyUp) Up _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just Parar) jogo,DentroJogo,score,imgs,tempo )
novoEstado (EventKey (SpecialKey KeyDown) Up _ _) (jogo, DentroJogo, score, imgs, tempo) = return $ pontos1 (atualiza [] (Just Parar) jogo,DentroJogo,score,imgs,tempo )
novoEstado e x = return x


main :: IO ()
main = do
    imgs <- carregarImagens
    playIO janela corFundo fr (estadoInicialMenu imgs) desenharEstado novoEstado tempo

     
