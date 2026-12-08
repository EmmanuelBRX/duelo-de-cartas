module Combate where

import Cartas
import System.Random

data Acao = Ataque | Defender
    deriving (Show, Eq)

data Lado = Jogador | Computador
    deriving (Show, Eq)

data EstadoCombate = EstadoCombate
    { vidaJogador                :: Int
    , vidaComputador             :: Int
    , iniciativa                 :: String
    , vezAtual                   :: String
    , defesaJogador              :: Bool
    , defesaComputador           :: Bool
    , combateTerminado           :: Bool
    , habilidadeJogadorUsada     :: Bool
    , habilidadeComputadorUsada  :: Bool
    , queimaduraJogador          :: Int
    , queimaduraComputador       :: Int
    , regeneracaoJogador         :: Int
    , regeneracaoComputador      :: Int
    , maldicaoJogador            :: Int
    , maldicaoComputador         :: Int
    , vidaJogadorMaxima          :: Int
    , vidaComputadorMaxima       :: Int

    -- Efeitos temporários das cartas de suporte
    , forcaPendenteJogador       :: Bool
    , forcaPendenteComputador    :: Bool
    , escudoPendenteJogador      :: Bool
    , escudoPendenteComputador   :: Bool

    -- Controle de uso de suporte no combate atual
    , suporteUsadoJogador        :: Bool
    , suporteUsadoComputador     :: Bool
    } deriving (Show)

sortearIniciativa :: IO String
sortearIniciativa = do
    numero <- randomRIO (1 :: Int, 2)
    if numero == 1 then return "Jogador" else return "Computador"

criarCombate :: Carta -> Carta -> String -> EstadoCombate
criarCombate jogador computador quemComeca =
    EstadoCombate
        { vidaJogador = vida jogador
        , vidaComputador = vida computador
        , iniciativa = quemComeca
        , vezAtual = quemComeca
        , defesaJogador = False
        , defesaComputador = False
        , combateTerminado = False
        , habilidadeJogadorUsada = False
        , habilidadeComputadorUsada = False
        , queimaduraJogador = 0
        , queimaduraComputador = 0
        , regeneracaoJogador = 0
        , regeneracaoComputador = 0
        , maldicaoJogador = 0
        , maldicaoComputador = 0
        , vidaJogadorMaxima = vida jogador
        , vidaComputadorMaxima = vida computador
        , forcaPendenteJogador = False
        , forcaPendenteComputador = False
        , escudoPendenteJogador = False
        , escudoPendenteComputador = False
        , suporteUsadoJogador = False
        , suporteUsadoComputador = False
        }
    

criarCombateComVida :: Carta -> Carta -> Int -> Int -> String -> EstadoCombate
criarCombateComVida jogador computador hpJogador hpComputador quemComeca =
    (criarCombate jogador computador quemComeca)
        { vidaJogador = max 0 (min (vida jogador) hpJogador)
        , vidaComputador = max 0 (min (vida computador) hpComputador)
        }


calcularDano :: Carta -> Carta -> Int
calcularDano atacante defensor =
    max 1 (ataque atacante - defesa defensor)

aplicarDanoComputador :: Int -> EstadoCombate -> EstadoCombate
aplicarDanoComputador dano estado =
    verificarFimCombate (estado
        { vidaComputador = max 0 (vidaComputador estado - dano) })

verificarFimCombate :: EstadoCombate -> EstadoCombate
verificarFimCombate estado =
    estado
        { combateTerminado =
            vidaJogador estado <= 0 || vidaComputador estado <= 0
        }

verificarVencedor :: EstadoCombate -> String
verificarVencedor estado
    | vidaJogador estado <= 0 && vidaComputador estado <= 0 = "Empate"
    | vidaJogador estado <= 0 = "Computador"
    | vidaComputador estado <= 0 = "Jogador"
    | otherwise = "Combate em andamento"

processarEfeitosTurno :: Lado -> EstadoCombate -> EstadoCombate
processarEfeitosTurno lado estado
    | combateTerminado estado = estado
    | lado == Jogador =
        let dano = if queimaduraJogador estado > 0 then 3 else 0
            cura = if regeneracaoJogador estado > 0 then 3 else 0
            vidaAposDano = max 0 (vidaJogador estado - dano)
            novaVida =
                if vidaAposDano == 0
                    then 0
                    else min (vidaJogadorMaxima estado) (vidaAposDano + cura)
            novoEstado = estado
                { vidaJogador = novaVida
                , queimaduraJogador = max 0 (queimaduraJogador estado - 1)
                , regeneracaoJogador = max 0 (regeneracaoJogador estado - 1)
                }
        in verificarFimCombate novoEstado
    | otherwise =
        let dano = if queimaduraComputador estado > 0 then 3 else 0
            cura = if regeneracaoComputador estado > 0 then 3 else 0
            vidaAposDano = max 0 (vidaComputador estado - dano)
            novaVida =
                if vidaAposDano == 0
                    then 0
                    else min (vidaComputadorMaxima estado) (vidaAposDano + cura)
            novoEstado = estado
                { vidaComputador = novaVida
                , queimaduraComputador = max 0 (queimaduraComputador estado - 1)
                , regeneracaoComputador = max 0 (regeneracaoComputador estado - 1)
                }
        in verificarFimCombate novoEstado

passarTurno :: EstadoCombate -> EstadoCombate
passarTurno estado
    | combateTerminado estado = estado
    | vezAtual estado == "Jogador" =
        let fimDoTurno = estado
                { maldicaoJogador = max 0 (maldicaoJogador estado - 1)
                , vezAtual = "Computador"
                }
        in processarEfeitosTurno Computador fimDoTurno
    | otherwise =
        let fimDoTurno = estado
                { maldicaoComputador = max 0 (maldicaoComputador estado - 1)
                , vezAtual = "Jogador"
                }
        in processarEfeitosTurno Jogador fimDoTurno

calcularDanoFinal :: Int -> Bool -> Bool -> Bool -> Int
calcularDanoFinal dano defendendo forca escudo =
    let danoComForca =
            if forca then (dano * 3 + 1) `div` 2 else dano

        danoComDefesa =
            if defendendo
                then max 1 (danoComForca `div` 2)
                else danoComForca

        danoFinal =
            if escudo
                then max 1 (danoComDefesa `div` 2)
                else danoComDefesa

    in danoFinal

-- A maldicao dura dois turnos, mas sempre reduz 5 pontos de ataque.
reducaoAtaquePorMaldicao :: Int -> Int
reducaoAtaquePorMaldicao duracao
    | duracao > 0 = 5
    | otherwise = 0

aplicarDanoHabilidade :: Lado -> Int -> Carta -> EstadoCombate -> (EstadoCombate, Int)
aplicarDanoHabilidade ladoAtacante poder defensor estado =
    let (vidaAlvo, defesaAtiva, ladoAlvo, maldicaoAtacante) =
            case ladoAtacante of
                Jogador ->
                    (vidaComputador estado, defesaComputador estado,
                     Computador, maldicaoJogador estado)

                Computador ->
                    (vidaJogador estado, defesaJogador estado,
                     Jogador, maldicaoComputador estado)

        forcaAtiva = case ladoAtacante of
            Jogador -> forcaPendenteJogador estado
            Computador -> forcaPendenteComputador estado

        escudoAtivo = case ladoAlvo of
            Jogador -> escudoPendenteJogador estado
            Computador -> escudoPendenteComputador estado

        poderEfetivo = max 0 (poder - reducaoAtaquePorMaldicao maldicaoAtacante)
        danoBase = max 1 (poderEfetivo - defesa defensor)

        danoFinal = calcularDanoFinal danoBase defesaAtiva forcaAtiva escudoAtivo
        danoReal = min vidaAlvo danoFinal

        estadoComDano = case ladoAlvo of
            Jogador -> estado
                { vidaJogador = max 0 (vidaJogador estado - danoFinal)
                , defesaJogador = False
                , escudoPendenteJogador = False
                , forcaPendenteComputador = False
                }

            Computador -> estado
                { vidaComputador = max 0 (vidaComputador estado - danoFinal)
                , defesaComputador = False
                , escudoPendenteComputador = False
                , forcaPendenteJogador = False
                }

        novoEstado = verificarFimCombate estadoComDano

    in (novoEstado, danoReal)

executarDanoDireto :: Lado -> Int -> EstadoCombate -> EstadoCombate
executarDanoDireto ladoDefensor dano estado
    | combateTerminado estado = estado
    | otherwise =
        let escudoAtivo = case ladoDefensor of
                Jogador -> escudoPendenteJogador estado
                Computador -> escudoPendenteComputador estado

            danoFinal = calcularDanoFinal dano False False escudoAtivo

            novoEstado = case ladoDefensor of
                Jogador -> estado
                    { vidaJogador = max 0 (vidaJogador estado - danoFinal)
                    , escudoPendenteJogador = False
                    }

                Computador -> estado
                    { vidaComputador = max 0 (vidaComputador estado - danoFinal)
                    , escudoPendenteComputador = False
                    }

        in verificarFimCombate novoEstado

executarAtaque :: Lado -> Carta -> Carta -> EstadoCombate -> EstadoCombate
executarAtaque ladoDefensor atacante defensor estado
    | combateTerminado estado = estado
    | otherwise =
        let ladoAtacante = if ladoDefensor == Jogador then Computador else Jogador

            maldicaoAtacante = case ladoAtacante of
                Jogador -> maldicaoJogador estado
                Computador -> maldicaoComputador estado

            defesaAtiva = case ladoDefensor of
                Jogador -> defesaJogador estado
                Computador -> defesaComputador estado

            forcaAtiva = case ladoAtacante of
                Jogador -> forcaPendenteJogador estado
                Computador -> forcaPendenteComputador estado

            escudoAtivo = case ladoDefensor of
                Jogador -> escudoPendenteJogador estado
                Computador -> escudoPendenteComputador estado

            poderEfetivo = max 0 (ataque atacante - reducaoAtaquePorMaldicao maldicaoAtacante)
            dano = max 1 (poderEfetivo - defesa defensor)

            danoFinal = calcularDanoFinal dano defesaAtiva forcaAtiva escudoAtivo

            estadoComDano = case ladoDefensor of
                Jogador -> estado
                    { vidaJogador = max 0 (vidaJogador estado - danoFinal)
                    , defesaJogador = False
                    , escudoPendenteJogador = False
                    , forcaPendenteComputador = False
                    }

                Computador -> estado
                    { vidaComputador = max 0 (vidaComputador estado - danoFinal)
                    , defesaComputador = False
                    , escudoPendenteComputador = False
                    , forcaPendenteJogador = False
                    }

        in passarTurno (verificarFimCombate estadoComDano)

executarAcao :: Acao -> Carta -> Carta -> EstadoCombate -> EstadoCombate
executarAcao acao jogador computador estado
    | vezAtual estado /= "Jogador" = estado
    | combateTerminado estado = estado
    | otherwise =
        case acao of
            Ataque -> executarAtaque Computador jogador computador estado
            Defender -> passarTurno (estado { defesaJogador = True })

acaoComputador :: Carta -> Carta -> EstadoCombate -> EstadoCombate
acaoComputador cartaComputador cartaJogador estado
    | combateTerminado estado = estado
    | vezAtual estado == "Computador" =
        executarAtaque Jogador cartaComputador cartaJogador estado
    | otherwise = estado

sortearAcaoComputador :: IO Acao
sortearAcaoComputador = do
    numero <- randomRIO (1 :: Int, 2)
    if numero == 1 then return Ataque else return Defender

-- Estima o dano que cada personagem causaria no proximo ataque.
-- Considera maldicao do atacante e defesa ativa do alvo.
danoEstimado :: Int -> Int -> Int -> Bool -> Int
danoEstimado poder defesaAlvo duracaoMaldicao defendendo =
    let reducao = reducaoAtaquePorMaldicao duracaoMaldicao
        danoBase = max 1 (max 0 (poder - reducao) - defesaAlvo)
    in calcularDanoFinal danoBase defendendo False False

decidirAcaoComputador :: Carta -> Carta -> EstadoCombate -> IO Acao
decidirAcaoComputador cartaComputador cartaJogador estado
    | combateTerminado estado = return Ataque
    -- Se puder derrotar o jogador agora, nao perde a oportunidade.
    | danoDoComputador >= vidaJogador estado = return Ataque
    -- Se o proximo ataque do jogador for fatal, tenta reduzir o dano.
    | danoDoJogador >= vidaComputador estado = return Defender
    -- Com pouca vida, prefere defender quando o jogador pode causar mais dano.
    | vidaComputador estado <= vidaComputadorMaxima estado `div` 2
        && danoDoJogador > danoDoComputador = return Defender
    -- Caso contrario, continua pressionando com ataques.
    | otherwise = return Ataque
  where
    danoDoComputador =
        danoEstimado
            (ataque cartaComputador)
            (defesa cartaJogador)
            (maldicaoComputador estado)
            (defesaJogador estado)

    danoDoJogador =
        danoEstimado
            (ataque cartaJogador)
            (defesa cartaComputador)
            (maldicaoJogador estado)
            (defesaComputador estado)

-- Decide se vale a pena gastar a habilidade especial neste turno.
-- False significa que a IA guarda a habilidade para uma oportunidade melhor.
decidirUsarHabilidadeComputador :: Carta -> Carta -> EstadoCombate -> Bool
decidirUsarHabilidadeComputador cartaComputador cartaJogador estado
    | combateTerminado estado = False
    | habilidadeComputadorUsada estado = False
    | vezAtual estado /= "Computador" = False
    | otherwise =
        case habilidadeCarta cartaComputador of
            CancaoRevigorante ->
                vidaFaltandoComputador >= max 2 (curaDaCancao `div` 2)

            Regeneracao ->
                vidaFaltandoComputador >= 6
                    && regeneracaoComputador estado == 0

            PosturaDefensiva ->
                not (defesaComputador estado)
                    && danoDoJogador >= max 4 (vidaComputador estado `div` 3)

            Maldicao ->
                maldicaoJogador estado == 0
                    && ataque cartaJogador > defesa cartaComputador + 1

            Mordida ->
                vidaFaltandoComputador >= 2 || danoNormalEstimado >= vidaJogador estado

            -- Estas habilidades ofensivas são vantajosas para causar dano.
            TiroPreciso -> True
            GolpeDevastador -> True
            SoproDeFogo -> True
            AtaqueFurtivo -> True
            PancadaBrutal -> True
  where
    vidaFaltandoComputador =
        vidaComputadorMaxima estado - vidaComputador estado

    curaDaCancao = max 1 (vidaComputadorMaxima estado * 25 `div` 100)

    danoDoJogador =
        danoEstimado
            (ataque cartaJogador)
            (defesa cartaComputador)
            (maldicaoJogador estado)
            (defesaComputador estado)

    danoNormalEstimado =
        danoEstimado
            (ataque cartaComputador)
            (defesa cartaJogador)
            (maldicaoComputador estado)
            (defesaJogador estado)

acaoAutomaticaComputador :: Carta -> Carta -> EstadoCombate -> IO EstadoCombate
acaoAutomaticaComputador cartaComputador cartaJogador estado
    | combateTerminado estado = return estado
    | vezAtual estado /= "Computador" = return estado
    | otherwise = do
        acao <- decidirAcaoComputador cartaComputador cartaJogador estado
        case acao of
            Ataque -> return (executarAtaque Jogador cartaComputador cartaJogador estado)
            Defender -> return (passarTurno (estado { defesaComputador = True }))

usarTiroPreciso :: Carta -> EstadoCombate -> EstadoCombate
usarTiroPreciso arqueiro estado
    | habilidadeJogadorUsada estado = estado
    | combateTerminado estado = estado
    | vezAtual estado /= "Jogador" = estado
    | otherwise =
        let dano = ataque arqueiro

            danoComForca =
                if forcaPendenteJogador estado
                    then (dano * 3 + 1) `div` 2
                    else dano

            estadoComForcaConsumida =
                estado { forcaPendenteJogador = False }

            atingido =
                executarDanoDireto Computador danoComForca estadoComForcaConsumida

        in passarTurno (atingido { habilidadeJogadorUsada = True })

ladoNaVez :: Lado -> EstadoCombate -> Bool
ladoNaVez Jogador estado = vezAtual estado == "Jogador"
ladoNaVez Computador estado = vezAtual estado == "Computador"

marcarHabilidadeUsada :: Lado -> EstadoCombate -> EstadoCombate
marcarHabilidadeUsada Jogador estado = estado { habilidadeJogadorUsada = True }
marcarHabilidadeUsada Computador estado = estado { habilidadeComputadorUsada = True }

habilidadeJaUsada :: Lado -> EstadoCombate -> Bool
habilidadeJaUsada Jogador = habilidadeJogadorUsada
habilidadeJaUsada Computador = habilidadeComputadorUsada

curarLado :: Lado -> Int -> EstadoCombate -> EstadoCombate
curarLado Jogador quantidade estado =
    if vidaJogador estado <= 0 then estado else
        estado { vidaJogador = min (vidaJogadorMaxima estado) (vidaJogador estado + quantidade) }
curarLado Computador quantidade estado =
    if vidaComputador estado <= 0 then estado else
        estado { vidaComputador = min (vidaComputadorMaxima estado) (vidaComputador estado + quantidade) }

quantidadeCura :: Lado -> EstadoCombate -> Int
quantidadeCura Jogador estado =
    max 1 (vidaJogadorMaxima estado * 30 `div` 100)

quantidadeCura Computador estado =
    max 1 (vidaComputadorMaxima estado * 30 `div` 100)

usarCura :: Lado -> Int -> EstadoCombate -> EstadoCombate
usarCura lado quantidade estado
    | combateTerminado estado = estado
    | otherwise =
        case lado of
            Jogador
                | suporteUsadoJogador estado -> estado
                | vidaJogador estado <= 0 -> estado
                | otherwise ->
                    curarLado Jogador quantidade
                        (estado { suporteUsadoJogador = True })

            Computador
                | suporteUsadoComputador estado -> estado
                | vidaComputador estado <= 0 -> estado
                | otherwise ->
                    curarLado Computador quantidade
                        (estado { suporteUsadoComputador = True })

usarForca :: Lado -> EstadoCombate -> EstadoCombate
usarForca lado estado
    | combateTerminado estado = estado
    | otherwise =
        case lado of
            Jogador
                | suporteUsadoJogador estado -> estado
                | otherwise ->
                    estado
                        { forcaPendenteJogador = True
                        , suporteUsadoJogador = True
                        }

            Computador
                | suporteUsadoComputador estado -> estado
                | otherwise ->
                    estado
                        { forcaPendenteComputador = True
                        , suporteUsadoComputador = True
                        }


usarEscudo :: Lado -> EstadoCombate -> EstadoCombate
usarEscudo lado estado
    | combateTerminado estado = estado
    | otherwise =
        case lado of
            Jogador
                | suporteUsadoJogador estado -> estado
                | otherwise ->
                    estado
                        { escudoPendenteJogador = True
                        , suporteUsadoJogador = True
                        }

            Computador
                | suporteUsadoComputador estado -> estado
                | otherwise ->
                    estado
                        { escudoPendenteComputador = True
                        , suporteUsadoComputador = True
                        }

usarHabilidade :: Lado -> Carta -> Carta -> EstadoCombate -> IO EstadoCombate
usarHabilidade lado cartaAliada cartaInimiga estado
    | combateTerminado estado = return estado
    | not (ladoNaVez lado estado) = return estado
    | habilidadeJaUsada lado estado = return estado
    | otherwise = do
        let estadoUsado = marcarHabilidadeUsada lado estado
            ladoAlvo = if lado == Jogador then Computador else Jogador
            danoBase = ataque cartaAliada
            finalizar resultado =
                return (passarTurno (verificarFimCombate resultado))
            causarDano poder estadoAtual =
                fst (aplicarDanoHabilidade lado poder cartaInimiga estadoAtual)
            curar quantidade = curarLado lado quantidade estadoUsado

        case habilidadeCarta cartaAliada of
            TiroPreciso ->
                let forcaAtiva = case lado of
                        Jogador -> forcaPendenteJogador estadoUsado
                        Computador -> forcaPendenteComputador estadoUsado
                    danoFinal = calcularDanoFinal danoBase False forcaAtiva False
                    estadoSemForca = case lado of
                        Jogador -> estadoUsado { forcaPendenteJogador = False }
                        Computador -> estadoUsado { forcaPendenteComputador = False }
                    atingido = executarDanoDireto ladoAlvo danoFinal estadoSemForca
                in finalizar atingido
            CancaoRevigorante ->
                finalizar (curar (vida cartaAliada * 25 `div` 100))

            Maldicao ->
                let resultado = case ladoAlvo of
                        Jogador -> estadoUsado { maldicaoJogador = 2 }
                        Computador -> estadoUsado { maldicaoComputador = 2 }
                in finalizar resultado

            GolpeDevastador ->
                finalizar (causarDano (danoBase + 15) estadoUsado)

            SoproDeFogo ->
                let atingido = causarDano danoBase estadoUsado
                    resultado = case ladoAlvo of
                        Jogador -> atingido { queimaduraJogador = 2 }
                        Computador -> atingido { queimaduraComputador = 2 }
                in finalizar resultado

            AtaqueFurtivo -> do
                sorteio <- randomRIO (1 :: Int, 2)
                let poder = if sorteio == 1 then danoBase * 2 else danoBase
                finalizar (causarDano poder estadoUsado)

            Mordida ->
                let (atingido, danoReal) = aplicarDanoHabilidade lado danoBase cartaInimiga estadoUsado
                    cura = danoReal `div` 2
                    resultado = curarLado lado cura atingido
                in finalizar resultado

            PancadaBrutal ->
                finalizar (causarDano (danoBase * 2) estadoUsado)

            Regeneracao ->
                let resultado = case lado of
                        Jogador -> estadoUsado { regeneracaoJogador = 2 }
                        Computador -> estadoUsado { regeneracaoComputador = 2 }
                in finalizar resultado

            PosturaDefensiva ->
                let resultado = case lado of
                        Jogador -> estadoUsado { defesaJogador = True }
                        Computador -> estadoUsado { defesaComputador = True }
                in finalizar resultado
