{-|
Module      : Tarefa3
Description : Movimenta personagens no jogo
Copyright   : Guilherme Fidalgo Afonso <a106810@alunos.uminho.pt>
              Diogo Malheiro Pais <a107368@alunos.uminho.pt>

Módulo para a realização da Tarefa 3 de LI1 em 2023/24.
-}
module Tarefa3 where

import LI12324
import Tarefa1
import Mapa hiding (alcapao)

import Tarefa2


{-| A função movimenta tem como objetivo movimentar os inimigos e aplicar mudanças ao mapa e aos inimigos.
    Através das funções auxiliares, movimenta atualiza o movimento dos inimigos, regista se o jogador apanhou um colecionável
   e realiza a mudança do alçapãao por um bloco Vazio 
-}


movimenta :: Semente -> Tempo -> Jogo -> Jogo
movimenta semente tempo jogo =
    let
        inimigosMovidos = map (\ini -> moverInimigo semente tempo ini) (inimigos jogo)
        jogoComInimigosMovidos = jogo { inimigos = inimigosMovidos }
        jogoApanharColecionaveis = apanharcolecionaveis jogoComInimigosMovidos
        jogoComAlcapao = alcapao3 jogoApanharColecionaveis
        jogoComColisoes = bater jogoComAlcapao
    in jogoComColisoes

{-|
    A função moverPersonagem recebe um personagem e, dependendo da sua velocidade, altera a sua posição 

   ==Exemplo de utilização 

   >>> moverPersonagem Personagem {posicao = (0,0), velocidade = (1,0)}
      Personagem {posicao = (1,0), velocidade = (1,0)}
-}
moverPersonagem :: Personagem -> Personagem
moverPersonagem per@Personagem { posicao = (x1, y1), velocidade = (vx, vy) } =
    per { posicao = (x1 + (1 * vx), y1 + (1 * vy) ) }

gravidade1 :: Velocidade
gravidade1 = (0, -10)

{-| A função colisaohitbox recebe dois personagens e devolve um boleano.
    Um dos personagens é o jogador, com o aplicaDano = True, e o outro é um inimigo. Se o inimigo estiver na hitbox em frente ao jogador
   a função devolve True

   == Exemplo de utilização 

   >>> colisaohitbox  Personagem {tipo = Jogador, aplicaDano = (True,1), direcao = Este, posicao = (0,0), tamanho = (25,25)}  Personagem {posicao = (30,0)}
   True
-}
colisaohitbox :: Personagem -> Personagem  -> Bool
colisaohitbox per@Personagem {tipo = Jogador, aplicaDano = (True,g), direcao = dir, posicao = (x,y), tamanho = (larg,alt)}
              per1@Personagem {posicao = (x1,y1), tamanho = t} = case dir of
                Este ->  colisoesPersonagens per{posicao=(x+larg,y)} per1
                Oeste -> colisoesPersonagens per{posicao=(x-larg,y)} per1
                _ -> False
colisaohitbox x y = False

{-| A função bater atualiza o jogo se existir contacto entre o jogador e o inimigo.
    A função recebe o jogo e, usando as funções colisaohitbox e colisoesPersonagens, retira a vida dos personagens em caso de colisões.

   == Exemplo de utilização 

   >>> bater  Jogo {jogador = Personagem {tipo = Jogador, aplicaDano = (True,1), direcao = Este, posicao = (0,0), tamanho = (25,25)}, inimigos = Personagem {vida= 1, posicao = (30,0)}
   Jogo {jogador = Personagem {tipo = Jogador, aplicaDano = (True,1), direcao = Este, posicao = (0,0), tamanho = (25,25)}, inimigos = Personagem {vida= 0, posicao = (30,0)}
-}

bater :: Jogo -> Jogo
bater jogo@Jogo { jogador = matador@Personagem{aplicaDano = (danoAtivo, _)}, inimigos = (morto:restoInimigos) } =
    case (colisaohitbox matador morto , colisoesPersonagens matador morto) of
        (True, _) ->

                 bater jogo { inimigos = restoInimigos ++ [morto {vida = 0, aplicaDano = (False, 0)}] }

        (_, True) -> jogo { jogador = matador { vida = v1 - 1 } }
        _ -> jogo
  where
    Personagem { posicao = (x, y), vida = v1, aplicaDano = (_, temp), tamanho = (larg, _)} = matador
    Personagem { posicao = (_, _), vida = v, aplicaDano = (_, t1), tamanho = (_, _)} = morto
    
{-| A função aplicarGravidadeAoPersonagem aplica a gravidade ao personagem.
    A função recebe o mapa e um personagem e aplica o conceito de gravidade, quando o jogador não tiver uma plataforma por baixo, a sua velocidade diminui.

   == Exemplo de utilização 

   >>> aplicarGravidadeAoPersonagem mapa3 jogadorper 
       jogadorper 
-}

aplicarGravidadeAoPersonagem :: Mapa -> Personagem -> Personagem
aplicarGravidadeAoPersonagem mapa p@(Personagem {velocidade = (vx, vy), posicao = (x, y), emEscada = naEscada}) =
    if not naEscada then
        p { posicao = (x, y + vy), velocidade = (vx, novaVelocidadeVert) }
    else
        p
  where
    novaVelocidadeVert = if colisoesParede mapa3 p Sul then 0 else vy + 0.09 * (snd gravidade1)

{-| As funções apanharcolecionaveis, checarProximidade e atualizarEstadoJogador atualizam o jogo em relação aos colecionáveis.
    As função recebem o jogo e, se a posição do jogador for igual à de algum colecionável, o jogador adquire os benefícios do colecionável
   em questão, que é apagado da lista de colecionáveis. 

   == Exemplo de utilização 

   >>> apanharcolecionáveis Jogo {jogador = jogadorper, colecionáveis = [(Moeda, (-250,-249))]}
       Jogo {jogador = jogadorper{pontos = 100}, colecionáveis = []}
-}

apanharcolecionaveis :: Jogo -> Jogo
apanharcolecionaveis jogo@Jogo { colecionaveis = colecionaveis, jogador = personagem } =
    if checarProximidade jogo then
        let (jogoAtualizado, personagemAtualizado) = atualizarEstadoJogador jogo
        in jogoAtualizado { jogador = personagemAtualizado, colecionaveis = filter (notColidiu personagemAtualizado) colecionaveis }  -- Use a lista atualizada t de colecionáveis
    else jogo
  where
    notColidiu Personagem { posicao = (x, y), tamanho = (larg, alt) } (_, posicaoItem) =
        realParaMatriz tamanhoBloco posicaoItem /= realParaMatriz tamanhoBloco (x - (larg / 2), y) &&
        realParaMatriz tamanhoBloco posicaoItem /= realParaMatriz tamanhoBloco (x + (larg / 2), y)

checarProximidade :: Jogo -> Bool
checarProximidade Jogo { colecionaveis = colecionaveis, jogador = Personagem { posicao = (x, y), tamanho = (larg, alt), aplicaDano = (ver, temp) } } =
        any (\(_, posicaoItem) -> realParaMatriz tamanhoBloco posicaoItem == realParaMatriz tamanhoBloco (x - (larg / 2), y) ||
                                realParaMatriz tamanhoBloco posicaoItem == realParaMatriz tamanhoBloco (x + (larg / 2), y))
            colecionaveis

atualizarEstadoJogador :: Jogo -> (Jogo, Personagem)
atualizarEstadoJogador jogo@Jogo { colecionaveis = ((col, posicaoItem):t), jogador = per@(Personagem {tipo = Jogador, pontos = pont, posicao = posicaopersonagem, tamanho = tamanhopersonagem, aplicaDano = apl })} =
    let (updatedJogo, updatedPersonagem) = case col of
            Moeda -> (jogo { colecionaveis = t }, per { pontos = pont + 100 })
            Martelo -> (jogo { colecionaveis = t, jogador = updatedPer }, updatedPer)
                where updatedPer = per { aplicaDano = (True, 10), pontos = pont } 
    in (updatedJogo, updatedPersonagem)

{-| As funções alcapao3, modificarElemento, modificarColuna e modificarLinha atualizam o jogo em aos alçapões.
    As função recebem o jogo e, se o jogador se encontrar por cima de um alçapão, modificam a matriz e no lugar do alçapão é colocado
   um bloco vazio. 

   == Exemplo de utilização 

   >>> alcapao3 Jogo {mapa = Mapa ((x,y), _) _ [Plataforma, Alcapao, Plataforma], jogador = Personagem {posicao = (x+50,y)}}
       Jogo {mapa = Mapa ((x,y), _) _ [Plataforma, Vazio, Plataforma], jogador = Personagem {posicao = (x+50,y)}}
-}

alcapao3 :: Jogo -> Jogo
alcapao3 jogo@Jogo { mapa = (Mapa q w mapa1), jogador = jog@(Personagem {tipo = Jogador, posicao = (x, y)})} =
    case blocobaixo mapa1 (realParaMatriz tamanhoBloco (x, y)) of
        Just Alcapao ->  jogo { mapa= Mapa q w (modificarElemento mapa1 (realParaMatriz tamanhoBloco (x, y - tamanhoBloco)) Vazio)}
        _            -> jogo {mapa =Mapa q w mapa1}

modificarElemento :: Matriz Bloco -> Coordenada -> Bloco -> Matriz Bloco
modificarElemento matriz (i, j) novoElemento =
    if i < 0 || j < 0 || i >= length matriz || j >= length (head matriz)
        then matriz
        else modificarLinha matriz i (modificarColuna (head matriz) j novoElemento)

modificarColuna :: [Bloco] -> Int -> Bloco -> [Bloco]
modificarColuna lista j novoElemento =
    take j lista ++ [novoElemento] ++ drop (j + 1) lista

modificarLinha :: Matriz Bloco -> Int -> [Bloco] -> Matriz Bloco
modificarLinha matriz i novaLinha =
    take i matriz ++ [novaLinha] ++ drop (i + 1) matriz

{-| A função moverInimigo atualizam a posição dos inimigos.
    Dependendo do resultado de colisoesParede mapa3 inimigo, altera a posição do inimigo e da sua velocidade.

   == Exemplo de utilização 

   >>> moverInimigo 1 1 Jogador { tipo = Fantasma, velocidade = (5, 0), direcao= Este, ressalta = True, posicao =(-250,-249) }
       Jogador { tipo = Fantasma, velocidade = (5, 0), direcao= Este, ressalta = True, posicao =(-245,-249) }
-}   

moverInimigo :: Semente -> Tempo -> Personagem -> Personagem
moverInimigo semente tempo inimigo@Personagem { tipo = Fantasma, velocidade = (vy, _),direcao= dir, ressalta = True, posicao =(x,y) } =
    case dir of
        Este -> if colisoesParede mapa3 inimigo{posicao = (x+1,y)} Norte
         then moverPersonagem inimigo { direcao= Oeste, velocidade = (-vy, 0) }
         else moverPersonagem inimigo { velocidade = (vy, 0) }
        Oeste-> if colisoesParede mapa3 inimigo{posicao = (x-1,y)} Norte
         then moverPersonagem inimigo { direcao= Este, velocidade = (-vy, 0) }
         else moverPersonagem inimigo { velocidade = (vy, 0) }
moverInimigo _ _ inimigo = moverPersonagem inimigo
