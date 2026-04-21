{-|
Module      : Tarefa2
Description : Valida jogo
Copyright   : Guilherme Fidalgo Afonso <a106810@alunos.uminho.pt>
              Diogo Malheiro Pais <a107368@alunos.uminho.pt>

Módulo para a realização da Tarefa 2 de LI1 em 2023/24.
-}
module Tarefa2 where

import LI12324

import Mapa
import Tarefa1 




   
{-| A função valida tem como objetivo verificar se o um jogo está valido para começar ser jogado.
    Através de funçoes auxiliares, a função valida recebe um jogo e verifica se: existe uma 'chão' (uma linha de plataformas na última linha da matriz do mapa),
  se todos os inimigos têm o 'ressalta' == True, se o 'ressalta' do jogador == False, se existe colisão inicial entre o personagem e algum inimigo,
  se existem mais de 2 inimigos tendo os fantasmas apenas uma vida, se as escadas terminam ou começam numaa plataforma, se a largura do personagem é menor 
  que a largura de um alçapão e, por fim, se nenhum personagem ou colecionavel se encontra dentro de uma plataforma ou alçapão.   

  == Exemplo de utilização

  >>> valida estadoInicial
  True
-}


valida :: Jogo -> Bool
valida Jogo {mapa = Mapa _ _ mapa1 , inimigos = inimigos1@( Personagem {tipo = tip1 , posicao = (x1,y1), ressalta = r1, vida= v1 }:t),
  colecionaveis = colecionaveis1@((colecionavel,(x2,y2)):t2), jogador = jogador1@Personagem {tipo = Jogador , posicao = (x,y), ressalta = r, vida = v , tamanho = (larg,alt)}} 
  = chao (last mapa1)  && 
  ressalta1 inimigos1  &&
  r == False &&
  (colinicial jogador1 inimigos1) == False &&
  length inimigos1 >= 2 &&
  vidafant inimigos1  &&
  verificaTudo mapa1  &&
  larg <= tamanhoBloco && 
  estadentro (jogador1 : inimigos1) mapa1 tamanhoBloco  &&
  estadentrocol colecionaveis1 mapa1 tamanhoBloco 

  
   
{-| A função chao é a responsável por verificar se existe a linha de plataformas na última linha da matriz do mapa. 

  == Exemplo de utilização

  >>> chao mapa1 
  True

  >>> chao [[Plataforma,Vazio,Pltaforma], [Vazio,Vazio,Vazio], [Vazio,Plataforma,Plataforma]]
  False 
-}


chao :: Eq a => [a] -> Bool 
chao l = all (== head l) l

{-| A função ressalta1 é a responsável por verificar se todos os inimigos têm o 'ressalta' == True. Recebe uma lista de personagens e por recursividade
 devolve True se todos os personagens tiverem o 'ressalta' == True

  == Exemplo de utilização

  >>> ressalta1 eni
  True

  >>> ressalta1 [Personagem {ressalta = False}]
  False 
-}

ressalta1 :: [Personagem] -> Bool
ressalta1 [] = True
ressalta1 (Personagem {ressalta = r} : t) = if r 
  then ressalta1 t 
  else False

{-| A função colinicial é a responsável por verificar se existe colisão inicial entre o personagem e algum inimigo. Recebe um personagem do tipo jogador
  e uma lista de personagens(inimigos) e verifica se existe colisoesPersonagem entre o jogador e algum personagem. 

  == Exemplo de utilização

  >>> colinicial jogadorper eni
  False

  >>> colinicial Personagem{tipo=Jogador, posicao = (0,0), tamanho = (50,50)} ((Personagem {posicao= (49,0), tamanho = (50,50)}):t)
  True
-}

colinicial :: Personagem -> [Personagem] -> Bool
colinicial _ [] = True  
colinicial jogador@(Personagem {tipo = Jogador, posicao = (x, y)}) (p@(Personagem {tipo = t1, posicao = (x1, y1)}) : t) =
    ((colisoesPersonagens jogador p)) && colinicial jogador t

{-| A função vidafaant é a responsável por verificar se todos os fantasmas têm apenas uma vida.

  == Exemplo de utilização

  >>> vidafant eni
  True

-}

vidafant :: [Personagem] -> Bool
vidafant [] = True
vidafant [Personagem{tipo = MacacoMalvado} ] = True
vidafant (Personagem {tipo = Fantasma , vida = v} : t) = (v == 1) && vidafant t


blococima :: Matriz a -> Coordenada -> Maybe a
blococima mapa1 (x, y) = obterValor mapa1 (x , y-1)

blocobaixo :: Matriz a -> Coordenada -> Maybe a
blocobaixo mapa1 (x, y) = obterValor mapa1 (x, y+1)


verificaescada :: [[Bloco]] -> Coordenada -> Bool
verificaescada mapa1 (x, y) =
    case obterValor mapa1 (x, y) of
        Just Escada ->
            case (blococima mapa1 (x, y), blocobaixo mapa1 (x, y)) of
                (Just Plataforma, _) -> True
                (_, Just Plataforma) -> True
                (Just Vazio, Just Vazio) -> False
                (Just Alcapao, Just Vazio) -> False
                (Just Vazio, Just Alcapao) -> False
                (Just Escada, Just Vazio) -> verificaescada mapa1 (x, y - 1) || verificaescada mapa1 (x, y + 1)
                (Just Vazio, Just Escada) -> verificaescada mapa1 (x, y + 1) || verificaescada mapa1 (x, y - 1)
                (Just Escada, Nothing) -> True
                (Nothing, Just Escada) -> True
                _ -> False
        _ -> True

{-| As funções blococima, blocobaixo, verificaescada e verificaTudo trabalham em conjunto para verificar se existem escadas que nem comecem nem terminem
 numa plataforma. As funções blococima e blocobaixo leem os blocos de cima e de baixo, respetivamente, aos de uma posição dada. A função verificaescada 
 verifica se, se o bloco da posição dada for uma Escada, os blocos dessa coluna formam uma escada válida, que termine ou acabe numa plataforma.
 A função verificaTudo aplica a função verificaescada a todos os blocos da matriz, verificando se na matriz existe alguma escada inválida.

  == Exemplo de utilização

  >>> verificaTudo mapa1
  True

-}

verificaTudo :: [[Bloco]] -> Bool
verificaTudo [] = True
verificaTudo mapa1 = all (\coord -> verificaescada mapa1 coord) coordenadas
  where
    coordenadas = [(x, y) | x <- [0 .. length (head mapa1) - 1], y <- [0 .. length mapa1 - 1]]

{-| A função estadentro é a responsável por verificar se existe algum personagem dentro de uma Plataforma ou Alçapão. Recebe a lista de todos os personagens,
  o tamanho dos blocos do mapa e a matriz de blocos. Se existir algum personagem dentro de uma plataforma a função devolve Faalse.

  == Exemplo de utilização

  >>> estadentro (jogadorper : eni) mapa1 tamanhoBloco
  True

-}

estadentro :: [Personagem] -> Matriz Bloco -> TamanhoBloco -> Bool 
estadentro [] _ _ = True
estadentro (Personagem {posicao = (x, y), tamanho = (larg, alt)} : t) matriz tamanhoBloco =
    case getElemento matriz tamanhoBloco (x, y - (alt / 2)) of
        Just Vazio -> estadentro t matriz tamanhoBloco 
        Just Escada -> estadentro t matriz tamanhoBloco
        _ -> False

{-| A função estadentrocol é a responsável por verificar se existe algum colecionável dentro de uma plataforma ou alçapão. 
 O funcionamento é igual ao da função estadentro, ms invés de receber uma lista de personagens, recebe uma lista de duplos (Colecionavel, Posicao).

  == Exemplo de utilização

  >>> estadentrocol col
  True

-}

estadentrocol :: [(Colecionavel, Posicao)] -> [[Bloco]] -> TamanhoBloco -> Bool
estadentrocol [] m w = True
estadentrocol ((col,(x,y)):t) mapa1 tamanhoBloco = 
  case getElemento mapa1 tamanhoBloco (x,y) of 
    Just Vazio -> estadentrocol t mapa1 tamanhoBloco
    Just Escada -> estadentrocol t mapa1 tamanhoBloco
    _ -> False 