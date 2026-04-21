{-|
Module      : Tarefa3
Description : Construção do mapa
Copyright   : Guilherme Fidalgo Afonso <a106810@alunos.uminho.pt>
              Diogo Malheiro Pais <a107368@alunos.uminho.pt>

Módulo para a realização da Tarefa 3 de LI1 em 2023/24.
-}

module Mapa where 

import LI12324
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import Data.Maybe 



type Matriz a = [[a]]


data Imagem = Alcapaos | Vazios | Plataformas | Escadas | Estrela | Jogador1o | Jogador1e | Fantasma1 | Macaco | Martelo1 | Moeda1 | Jogadorarmae | Jogadorarmao deriving (Show, Eq)
              

type Imagens = [(Imagem, Picture)]

type Coordenada = (Int,Int)

type TamanhoBloco = Double

{-|
    A função stringParaMapa recebe uma matriz de Char e transforma em uma matriz de blocos.
    Depois o mapa1 foi feito aplicando a função stringParaMapa a uma matriz de Char  .

-}

mapa1 :: [[Bloco]]
mapa1 =   stringParaMapa ["------------",
                          "|          |",
                          "|          |",
                          "--------=---",
                          "    |       ",
                          "    |       ",
                          "------------",
                          "        |   ",
                          "        |   ",
                          "------------"
                          ]

stringParaMapa :: Matriz Char -> [[Bloco]]
stringParaMapa  =map  linha 
  where
    linha :: String -> [Bloco]
    linha "" = []
    linha (h:t)
      | h == '-' = Plataforma : linha t
      | h == ' ' = Vazio : linha t
      | h == '=' = Alcapao : linha t
      | h == '|' = Escada : linha t

{-|
    As funções desenhabloco, desenhaLinha e desenhaMapa são usadas em conjunto para desenhar o mapa na janela de jogo.
    A funçao desenhabloco constroi cada bloco recebendo as imagens e aplicando a picture correspondente a cada tipo de bloco na posição dada.
    A função desenhLinha desenha uma linha do mapa usando a função desenhabloco e aplicando-a por recursividade a todos os elementos da lista. 
    A funçõ desenhaMapa aplica a função desenhaLinha a todas as listas da matriz de blocos. 

-}

desenhabloco :: Imagens -> Bloco -> Posicao -> Picture 
desenhabloco imgs bloco ( x,y) = Translate (realToFrac x) (realToFrac y)  $  getImagem key imgs
  where
    key = case bloco of 
      Plataforma -> Plataformas
      Vazio -> Vazios
      Escada -> Escadas
      Alcapao -> Alcapaos

desenhaLinha :: Imagens -> [Bloco] -> Posicao -> [Picture]
desenhaLinha _ [] _ = [blank]
desenhaLinha imgs linha (x, y) =
  desenhabloco imgs (head linha) (x, y) :
  desenhaLinha imgs (tail linha) (x + tamanhoBloco, y) 

desenhaMapa :: Imagens -> [[Bloco]] -> Posicao -> [Picture]
desenhaMapa _ [] _ = [blank]
desenhaMapa imgs mapa (x, y) =
  desenhaLinha imgs (last mapa) (x, y) ++
  desenhaMapa imgs (init  mapa) (x, tamanhoBloco + y)

{-|
    As funções desenhaEstrela e desenharColecionaveis desenham, respetivamente, a estrela (local final do mapa) e todos colecionáveis no mapa
-}
desenhaEstrela :: Imagens -> Posicao -> Picture
desenhaEstrela imgs (x,y) = Translate (realToFrac x) (realToFrac y) $ Scale 0.2 0.2 $ getImagem Estrela imgs

desenharColecionaveis :: (Colecionavel, Posicao) -> Imagens -> Picture 
desenharColecionaveis (col,(x,y)) imgs = Translate (realToFrac x) (realToFrac y) $ Scale 0.4 0.4 $ getImagem key  imgs
   where 
    key = case col of 
      Martelo -> Martelo1
      Moeda -> Moeda1 

{-|
    caarregarImagens importa as imagens de tipo bmp e associa-as aos blocos, personagens e colecionáveis
-}

carregarImagens ::  IO Imagens
carregarImagens = do
   alcapao <- loadBMP "./imgens/alcapao.bmp"
   escada <- loadBMP "./imgens/escada.bmp"
   plataforma <- loadBMP "./imgens/plataforma.bmp"
   vazio <- loadBMP "./imgens/vazio.bmp"
   estrela <- loadBMP "./imgens/estrela.bmp"
   jogador1o <- loadBMP "./imgens/jogador1.bmp"
   fantasma1 <- loadBMP "./imgens/fantasma1.bmp"
   macaco <- loadBMP "./imgens/macaco.bmp"
   martelo <- loadBMP "./imgens/martelo.bmp"
   moeda <- loadBMP "./imgens/moeda.bmp"
   jogador1e <- loadBMP "./imgens/jogador1e.bmp"
   jogadorarmae <- loadBMP "./imgens/jogdorarmae.bmp"
   jogadorarmao <- loadBMP "./imgens/jogdorarmao.bmp"
   let imgs = [(Alcapaos, alcapao), (Vazios, vazio), (Plataformas, plataforma), (Escadas, escada), (Estrela, estrela), (Jogador1o,jogador1o),
               (Fantasma1, fantasma1), (Macaco, macaco), (Martelo1,martelo), (Moeda1, moeda), (Jogador1e,jogador1e), (Jogadorarmae,jogadorarmae),(Jogadorarmao,jogadorarmao) ]

   return imgs


mapa2 :: Imagens -> Picture
mapa2 imgs = Pictures $ desenhaMapa imgs mapa1 (-300,-300 )

mapa3 :: Mapa
mapa3 = Mapa ((-250,-249),Este) (-200,50) mapa1

{-|
    A função getImagem recebe uma imagem e lista de imagens e devolve a Picture associada à imagem dada.
-}
getImagem :: Imagem -> Imagens -> Picture
getImagem k imgs= fromJust $ lookup k imgs

{-|
    A função obterValor recebe a matriz de blocos, uma coordenada e devolve o tipo do bloco daquela coordenada.

   ==Exemplo de utilização 

   >>> obterValor mapa1 (0,0)
       Just Plataforma
-}

obterValor :: Matriz a -> Coordenada -> Maybe a
obterValor matriz (col, row)
  | row >= 0 && col >= 0 && row < numRows && col < numCols = Just (matriz !! row !! col)
  | otherwise = Nothing
  where
    numRows = length matriz
    numCols = if numRows > 0 then length (head matriz) else 0
 
{-|
    A função realParaMatriz recebe o valor da largura de cada bloco e uma posição real, transformando-a em uma coordenada da matriz.

   ==Exemplo de utilização 

   >>> realParaMatriz tamanhoBloco (0,0)
       (6,4)
-}

realParaMatriz :: TamanhoBloco -> Posicao -> Coordenada
realParaMatriz tamanhoBloco (x, y) = (floor ((x + 300) / tamanhoBloco), floor (abs(y -200) / tamanhoBloco))

{-|
    A função getElemento recebe a matriz de blocos, o valor da largura de cada bloco e uma posição, devolvendo o tipo de bloco no qual aquela posição
    se encontra.

   ==Exemplo de utilização 

   >>> getElemento mapa1 tamanhoBloco (0,0)
       Just Vazio
-}   

getElemento :: Matriz Bloco -> TamanhoBloco -> Posicao -> Maybe Bloco
getElemento matriz tamanhoBloco ( x,y ) =
  let coordenadaMatriz = realParaMatriz tamanhoBloco (x, y)
  in obterValor matriz coordenadaMatriz

tamanhoBloco :: TamanhoBloco
tamanhoBloco = 50.0

semente :: Semente 
semente = 3

jogadorper ::  Personagem
jogadorper  = Personagem {velocidade = (0,0), tipo = Jogador, posicao= posin mapa3, direcao = Este, tamanho= (25,25), emEscada= False, ressalta=False, 
                          vida = 1, pontos=0, aplicaDano = (False,0)}
                          where posin :: Mapa -> Posicao
                                posin (Mapa (pos, dir) pos2 blocs) = pos

eni :: [Personagem]
eni = [fantasma1] ++ [fantasma2] ++ [macaco1]

fantasma2 :: Personagem 
fantasma2 = Personagem {velocidade = (-1,0), tipo=Fantasma, posicao = (0,-100), direcao = Oeste, tamanho = (15,15), emEscada = False, ressalta =True,
                        vida=1, pontos= 0, aplicaDano = (True, -1) }

fantasma1 :: Personagem 
fantasma1 = Personagem {velocidade = (1,0), tipo=Fantasma, posicao = (150,-250), direcao = Este, tamanho = (15,15), emEscada = False, ressalta = True,
                        vida=1, pontos= 0, aplicaDano = (True, -1) }

macaco1 ::  Personagem 
macaco1 = Personagem {velocidade = (0,0), tipo=MacacoMalvado, posicao = (0,75), direcao = Este, tamanho = (25,25), emEscada = False, ressalta =True,
                        vida=10000000, pontos= 0, aplicaDano = (True, -1) }

col :: [(Colecionavel,Posicao)]
col = [(Martelo, (-200,-240)),(Moeda, (-100, -210)),(Moeda, (100, -50))]