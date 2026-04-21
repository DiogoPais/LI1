{-|
Module      : Tarefa4
Description : Atualiza as velocidades das personagens no jogo
Copyright   : Guilherme Fidalgo Afonso <a106810@alunos.uminho.pt>
              Diogo Malheiro Pais <a107368@alunos.uminho.pt>

Módulo para a realização da Tarefa 4 de LI1 em 2023/24.
-}
module Tarefa4 where

import Data.Maybe
import LI12324
import Tarefa1
import Mapa 
import Tarefa2
import Tarefa3
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game


{-| A função atuliza pode receber uma lista de ações (para os inimigos), uma ação para o jogador e o jogo. 
    Devolve o jogo com o jogador e os inimigos atualizados pelas ações
-}   


atualiza :: [Maybe Acao] -> Maybe Acao -> Jogo -> Jogo
atualiza acoesInimigos acaoJogador jogo@Jogo { jogador = jog, inimigos = inimigos1 } =
    let novojogador = moverPersonagem1 (atualizaAcao acaoJogador (colisoesEscada mapa1 jog))
    in movimenta 3 0 jogo { jogador = novojogador, inimigos = inimigos1 }

{-| A função moverPersonagem1 é igual à função moverPersonagem, apenas é modificada para poder responder
   melhor ao valor da gravidade.
-}   

moverPersonagem1 :: Personagem -> Personagem
moverPersonagem1 per@Personagem { posicao = (x1, y1), velocidade = (vx, vy), direcao = dir } = if colisoesParede mapa3 per dir
    then per
    else per { posicao = (x1 + (1 * vx), y1 + (0.1 * vy) ) }

{-| A função atualizaAcao pode receber uma ação, um personagem e aplica a ação recebida ao personagem.
    A função declara o comportamento que cada ação tem no personagem e o comportamento do personamgem quando não à ação.

    == Exemplo de utilização 

    >>> atualizaAcao Just AndarDireita Personagem {posicao = (-250,-249) , velocidade = (1,0)}
        Personagem {posicao = (-249,-249) , velocidade = (1,0)}
-}   


atualizaAcao :: Maybe Acao -> Personagem -> Personagem
atualizaAcao (Just Subir) jog@Personagem { emEscada = True, velocidade = (vx, vy) } =  jog { velocidade = (0, 20) }    
atualizaAcao (Just Subir) jog@Personagem { emEscada = False, velocidade = (vx, vy) } = jog { velocidade = (vx, vy) }
atualizaAcao (Just Descer) jog@Personagem { emEscada = True, velocidade = (vx, vy) } =  jog { velocidade = (0, -20) }
atualizaAcao (Just Descer) jog@Personagem { emEscada = False, velocidade = (vx, vy) } = jog { velocidade = (vx, vy) }
atualizaAcao (Just AndarDireita) jog@Personagem { velocidade = (vx, vy) } = if colisoesParede mapa3 jog Este
    then jog { direcao = Oeste, velocidade = (-1, 0) }
    else jog { direcao = Este, velocidade = (2, vy) }
atualizaAcao (Just AndarEsquerda) jog@Personagem { velocidade = (vx, vy) } = if colisoesParede mapa3 jog Oeste
    then jog { direcao = Oeste, velocidade = (1, 0) }
    else  jog { direcao = Oeste, velocidade = (-2, vy) }
atualizaAcao (Just Parar) jog@Personagem { velocidade = (_, vy) } =
    jog { velocidade = (0, vy) }
atualizaAcao (Just Saltar) jog@Personagem { velocidade = (vx, vy) } = jog{velocidade = (vx,20)}
atualizaAcao _ jog@Personagem { velocidade = (vx, vy) } =
    jog

{-| A função colisoesEscada recebe a matriz de blocos e um personagem, atualizando o personagem na variavél emEscada, se a posição do personagem
   for igual à de um bloco do tipo Escada a função devolve o personagem com a variável emEscada = True.

    == Exemplo de utilização 

    >>> colisoesEscada mapa1 jogadorper
        jogadorper{emEscada = False}
-}   

colisoesEscada :: [[Bloco]] -> Personagem -> Personagem
colisoesEscada mapa1 jog@Personagem { posicao = (x, y), tamanho = (larg, alt), emEscada = z } =
    case  (getElemento mapa1 tamanhoBloco (x,y-200), getElemento mapa1 tamanhoBloco (x,y)) of
        (_,Just Escada) -> jog{emEscada = True}
        (Just Escada, _) -> jog{emEscada = True}
        
        _ -> jog{emEscada = False}



