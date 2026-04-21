{-|
Module      : Tarefa1
Description : Verifica colisões
Copyright   : Guilherme Fidalgo Afonso <a106810@alunos.uminho.pt>
              Diogo Malheiro Pais <a107368@alunos.uminho.pt>

Módulo para a realização da Tarefa 1 de LI1 em 2023/24.
-}
module Tarefa1 where

import LI12324
import Mapa
   
{-| A função colisoesParede tem como objetivo detetar se existe colisão com uma plataforma ou com o limite do mapa. 
    colisoesParede recebe um mapa, ao qual só utiliza a matriz de blocos, e a direção e posição de um personagem, verificando se, dependendo da direção, 
  o próximo bloco será uma plataforma, um alçapão ou se não existe bloco, estando o personagem no limite do mapa.

  == Exemplo de utilização

  >>> colisoesParede mapa3 jogadorper
  False 
-}

colisoesParede :: Mapa -> Personagem -> Direcao -> Bool
colisoesParede (Mapa _ _ mapa1) Personagem {posicao = (x, y), direcao = dir} dir1=
    case dir1 of
        Este -> colisaoPlataforma ( x + 1, y)
        Oeste -> colisaoPlataforma ( x - 1, y)
        Norte -> colisaoPlataforma ( x, y + 1)
        Sul -> colisaoPlataforma ( x,y - 6)
  where
    colisaoPlataforma coord =
        case getElemento mapa1 tamanhoBloco coord of
            Just Plataforma -> True
            Just Alcapao -> True
            Nothing -> True
            _ -> False

   
{-| A função colisoesPersonagens tem como objetivo detetar se existe colisões entre os personagens. 
    colisoesParede dois personagens e utiliza os seus tamanhos e posições, devolvendo True se um personagem estiver dentro da "hitbox" do outro personagem
   ou False se isso não acontecer. 

  == Exemplo de utilização

  >>> colisoesPersonagens jogadorper fantasma1
  False 

  >>> colisoesPersonagens Personagem {posicao = (0,0), tamanho = (50,50)} Personagem {posicao = (40,0), tamanho = (50,50)}
  True
-}


colisoesPersonagens :: Personagem -> Personagem -> Bool
colisoesPersonagens Personagem {tamanho = (x,y), posicao = (a,b)} Personagem {tamanho = (x1,y1), posicao = (a1,b1)} =
    not (a + (x / 2) < a1 - (x1 / 2) || a1 + (x1 / 2) < a - (x / 2) || b + (y / 2) < b1 - (y1 / 2) || b1 + (y1 / 2) < b - (y / 2))



