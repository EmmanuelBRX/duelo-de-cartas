module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import Graphics.Gloss.Juicy
import Cartas
import Combate
import Data.List (sortOn)
import System.Random (randomRIO)
import System.Exit (exitSuccess)

-- Funcoes do combate

mostrarEstado :: EstadoCombate -> IO ()
mostrarEstado estado = do
    putStrLn $ "HP do jogador: " ++ show (vidaJogador estado)
    putStrLn $ "HP do computador: " ++ show (vidaComputador estado)
    putStrLn $ "Defesa do jogador ativa: " ++ show (defesaJogador estado)
    putStrLn $ "Defesa do computador ativa: " ++ show (defesaComputador estado)
    putStrLn $ "Queimadura (jogador/computador): "
        ++ show (queimaduraJogador estado) ++ " / "
        ++ show (queimaduraComputador estado)
    putStrLn $ "Regeneracao (jogador/computador): "
        ++ show (regeneracaoJogador estado) ++ " / "
        ++ show (regeneracaoComputador estado)
    putStrLn $ "Maldicao (jogador/computador): "
        ++ show (maldicaoJogador estado) ++ " / "
        ++ show (maldicaoComputador estado)
    putStrLn $ "Proxima vez: " ++ vezAtual estado
    putStrLn "----------------------------------------"

executarTurnoComputador :: Carta -> Carta -> EstadoCombate -> IO EstadoCombate
executarTurnoComputador cartaComputador cartaJogador estado = do
    acao <- decidirAcaoComputador cartaComputador cartaJogador estado
    case acao of
        Ataque -> do
            putStrLn $ nomeCarta cartaComputador ++ " escolheu ATACAR."
            return (executarAtaque Jogador cartaComputador cartaJogador estado)
        Defender -> do
            putStrLn $ nomeCarta cartaComputador ++ " escolheu DEFENDER."
            return (passarTurno (estado { defesaComputador = True }))

simularCombate :: Carta -> Carta -> EstadoCombate -> IO EstadoCombate
simularCombate cartaJogador cartaComputador estado
    | combateTerminado estado = return estado
    | vezAtual estado == "Jogador" = do
        putStrLn "\n--- TURNO DO JOGADOR ---"
        if not (habilidadeJogadorUsada estado)
            then do
                putStrLn $ nomeCarta cartaJogador ++ " usa: " ++ show (habilidadeCarta cartaJogador)
                novoEstado <- usarHabilidade Jogador cartaJogador cartaComputador estado
                mostrarEstado novoEstado
                simularCombate cartaJogador cartaComputador novoEstado
            else do
                putStrLn $ nomeCarta cartaJogador ++ " escolheu ATACAR."
                let novoEstado = executarAcao Ataque cartaJogador cartaComputador estado
                mostrarEstado novoEstado
                simularCombate cartaJogador cartaComputador novoEstado
    | otherwise = do
        putStrLn "\n--- TURNO DO COMPUTADOR ---"
        if not (habilidadeComputadorUsada estado)
            then do
                let usarEspecial =
                        decidirUsarHabilidadeComputador cartaComputador cartaJogador estado
                if usarEspecial
                    then do
                        putStrLn $ nomeCarta cartaComputador
                            ++ " decidiu usar a habilidade: "
                            ++ show (habilidadeCarta cartaComputador)
                        novoEstado <- usarHabilidade Computador cartaComputador cartaJogador estado
                        mostrarEstado novoEstado
                        simularCombate cartaJogador cartaComputador novoEstado
                    else do
                        putStrLn $ nomeCarta cartaComputador
                            ++ " decidiu guardar sua habilidade especial."
                        novoEstado <- executarTurnoComputador cartaComputador cartaJogador estado
                        mostrarEstado novoEstado
                        simularCombate cartaJogador cartaComputador novoEstado
            else do
                novoEstado <- executarTurnoComputador cartaComputador cartaJogador estado
                mostrarEstado novoEstado
                simularCombate cartaJogador cartaComputador novoEstado

rodarTesteCombate :: IO ()
rodarTesteCombate = do
    let cartaJogador = cartas !! 2
    let cartaComputador = cartas !! 1
    putStrLn "\n========== COMBATE COMPLETO =========="
    putStrLn $ "JOGADOR: " ++ nomeCarta cartaJogador
    putStrLn $ "COMPUTADOR: " ++ nomeCarta cartaComputador
    iniciativaSorteada <- sortearIniciativa
    putStrLn $ "Iniciativa sorteada: " ++ iniciativaSorteada
    let estadoInicial = criarCombate cartaJogador cartaComputador iniciativaSorteada
    mostrarEstado estadoInicial
    resultado <- simularCombate cartaJogador cartaComputador estadoInicial
    putStrLn "\n========== RESULTADO FINAL =========="
    case verificarVencedor resultado of
        "Jogador" ->
            putStrLn $ "O JOGADOR venceu! " ++ nomeCarta cartaJogador
                ++ " derrotou " ++ nomeCarta cartaComputador ++ "."
        "Computador" ->
            putStrLn $ "O COMPUTADOR venceu! " ++ nomeCarta cartaComputador
                ++ " derrotou " ++ nomeCarta cartaJogador ++ "."
        "Empate" -> putStrLn "O combate terminou em empate."
        _ -> putStrLn "O combate terminou sem um vencedor definido."
    print resultado
    
data InventarioSuporte = InventarioSuporte
    { forcaDisponivel  :: Bool
    , escudoDisponivel :: Bool
    , curaDisponivel   :: Bool
    } deriving (Show, Eq)

inventarioInicial :: InventarioSuporte
inventarioInicial = InventarioSuporte True True True

-- Telas do jogo

data Tela
    = MenuPrincipal
    | SelecaoCartas
    | Arena
    deriving (Show, Eq)

data Mundo = Mundo
    { imagensCartas      :: [(Carta, Picture)]
    , cartasSelecionadas :: [Int]
    , selecaoConfirmada  :: Bool
    , indicesComputador  :: [Int]
    , ordemComputador    :: [Int]
    , imagemArena        :: Picture
    , mensagem           :: String
    , estadoCombate      :: Maybe EstadoCombate
    , tempoPensando      :: Float
    , resultadoPartida   :: Maybe String
    , telaAtual          :: Tela
    , inventarioJogador  :: InventarioSuporte
    , inventarioComputador :: InventarioSuporte
    }

larguraJanela, alturaJanela :: Int
larguraJanela = 1200
alturaJanela = 850

posicaoCarta :: Int -> (Float, Float)
posicaoCarta indice =
    let coluna = indice `mod` 5
        linha = indice `div` 5
        xs = [-480, -240, 0, 240, 480]
        ys = [150, -165]
    in (xs !! coluna, ys !! linha)

-- Funcoes de desenho

desenharTexto :: Float -> Float -> Float -> Color -> String -> Picture
desenharTexto x y tamanho cor conteudo =
    translate x y (scale tamanho tamanho (color cor (Text conteudo)))

desenharTextoCentralizado :: Float -> Float -> Float -> Color -> String -> Picture
desenharTextoCentralizado x y tamanho cor conteudo =
    let larguraTexto = fromIntegral (length conteudo) * 80 * tamanho
    in translate (x - larguraTexto / 2) (y - 10)
        (scale tamanho tamanho (color cor (Text conteudo)))

desenharUmaCarta :: Mundo -> Int -> (Carta, Picture) -> Picture
desenharUmaCarta mundo indice (carta, imagem) =
    let (x, y) = posicaoCarta indice
        imagemCarta = translate x y (scale 0.9 0.9 imagem)
        ehJogador = indice `elem` cartasSelecionadas mundo
        ehComputador = indice `elem` indicesComputador mundo
        corMoldura =
            if ehJogador
                then makeColor 0.15 0.85 0.35 1
                else makeColor 1 0.20 0.20 1
        moldura =
            translate x y
                (color corMoldura (rectangleWire 190 270))
        nome = desenharTexto (x - 85) (y - 153) 0.12 white
            (nomeCarta carta)
        textoIndicador =
            if ehJogador then "JOGADOR" else "COMPUTADOR"
        indicador =
            desenharTexto (x - 70) (y + 145) 0.10
                corMoldura textoIndicador
    in Pictures $
        [imagemCarta, nome]
        ++ [moldura | ehJogador || ehComputador]
        ++ [indicador | ehJogador || ehComputador]

desenharBotao :: Mundo -> Picture
desenharBotao mundo
    | selecaoConfirmada mundo = Blank
    | otherwise =
        let habilitado = length (cartasSelecionadas mundo) == 5
            corFundo =
                if habilitado
                    then makeColor 0.10 0.38 0.19 1
                    else makeColor 0.18 0.19 0.22 1
            corDourada =
                if habilitado
                    then makeColor 0.90 0.70 0.28 1
                    else makeColor 0.42 0.42 0.42 1
            sombra =
                translate 0 (-372)
                    (color (makeColor 0 0 0 0.55)
                        (rectangleSolid 350 76))
            borda =
                translate 0 (-365)
                    (color corDourada
                        (rectangleSolid 344 74))
            fundo =
                translate 0 (-365)
                    (color corFundo
                        (rectangleSolid 330 65))
            brilho =
                translate 0 (-338)
                    (color (makeColor 1 1 1 0.15)
                        (rectangleSolid 310 2))
            contorno =
                translate 0 (-365)
                    (color corDourada
                        (rectangleWire 330 65))
            texto =
                desenharTextoCentralizado 0 (-365) 0.17
                    white "INICIAR COMBATE"
        in Pictures
            [ sombra
            , borda
            , fundo
            , brilho
            , contorno
            , texto
            ]

desenharBotaoAcao :: Float -> Float -> Color -> String -> Picture
desenharBotaoAcao x y cor texto =
    let fundo =
            translate x y
                (color cor (rectangleSolid 190 55))
        legenda =
            desenharTexto (x - 55) (y - 9) 0.16 white texto
    in Pictures [fundo, legenda]

nomesDaEquipe :: [Int] -> String
nomesDaEquipe indices =
    unwords
        [ nomeCarta (cartas !! indice)
        | indice <- indices
        ]

desenharBarraVida :: Float -> Float -> Int -> Int -> Picture
desenharBarraVida x y vidaAtual vidaMaxima =
    let largura = 300
        proporcao =
            max 0 (min 1 (fromIntegral vidaAtual / fromIntegral (max 1 vidaMaxima)))
        preenchimento = largura * proporcao
        fundo = translate x y (color (greyN 0.22) (rectangleSolid largura 24))
        barra =
            translate (x - largura / 2 + preenchimento / 2) y
                (color (makeColor 0.15 0.80 0.30 1)
                    (rectangleSolid preenchimento 24))
        contorno = translate x y (color white (rectangleWire largura 24))
        texto = desenharTexto (x - 35) (y - 6) 0.09 white
            (show vidaAtual ++ " / " ++ show vidaMaxima ++ " HP")
    in Pictures [fundo, barra, contorno, texto]

-- Tela de resultado

desenharArena :: Mundo -> Picture
desenharArena mundo =
    case resultadoPartida mundo of
        Just vencedor ->
            desenharResultado mundo vencedor
        Nothing ->
            desenharArenaCombate mundo

desenharResultado :: Mundo -> String -> Picture
desenharResultado mundo vencedor =
    let venceu = vencedor == "Jogador"
        empatou = vencedor == "Empate"
        corPrincipal =
            if empatou
                then makeColor 0.85 0.72 0.25 1
                else if venceu
                    then makeColor 0.95 0.70 0.18 1
                    else makeColor 0.85 0.18 0.18 1
        corBotao =
            if venceu
                then makeColor 0.10 0.42 0.20 1
                else if empatou
                    then makeColor 0.40 0.34 0.12 1
                    else makeColor 0.50 0.10 0.10 1
        fundo = scale 0.65 0.65 (imagemArena mundo)
        painel =
            color (makeColor 0.02 0.025 0.04 0.88)
                (rectangleSolid 650 570)
        molduraExterna =
            color corPrincipal (rectangleWire 650 570)
        molduraInterna =
            color corPrincipal (rectangleWire 630 550)
        titulo =
            desenharTexto (-155) 205 0.30 white "FIM DE PARTIDA"
        tituloResultado =
            if empatou
                then desenharTexto (-105) 105 0.38 corPrincipal "EMPATE!"
                else if venceu
                    then desenharTexto (-125) 105 0.42 corPrincipal "VITORIA!"
                    else desenharTexto (-125) 105 0.42 corPrincipal "DERROTA!"
        simbolo =
            if venceu
                then
                    Pictures
                        [ color corPrincipal
                            (translate 0 5
                                (polygon
                                    [(-65, 35), (-50, -25), (0, 5),
                                     (50, -25), (65, 35)]))
                        , color corPrincipal
                            (translate 0 (-25) (rectangleSolid 115 15))
                        , color corPrincipal
                            (translate (-40) 48 (circleSolid 12))
                        , color corPrincipal
                            (translate 0 65 (circleSolid 12))
                        , color corPrincipal
                            (translate 40 48 (circleSolid 12))
                        ]
                else
                    Pictures
                        [ color corPrincipal (circleSolid 48)
                        , color (makeColor 0.02 0.025 0.04 1)
                            (translate (-17) 8 (circleSolid 9))
                        , color (makeColor 0.02 0.025 0.04 1)
                            (translate 17 8 (circleSolid 9))
                        , color (makeColor 0.02 0.025 0.04 1)
                            (translate 0 (-18) (rectangleSolid 35 7))
                        ]
        descricao =
            if venceu
                then "Voce venceu todos os confrontos!"
                else if empatou
                    then "As duas equipes foram derrotadas!"
                    else "O computador venceu a partida!"
        textoDescricao =
            desenharTexto (-210) (-100) 0.16 white descricao
        linha =
            translate 0 (-140)
                (color corPrincipal (rectangleSolid 430 3))
        botaoFundo =
            translate 0 (-205)
                (color corBotao (rectangleSolid 360 65))
        botaoBorda =
            translate 0 (-205)
                (color corPrincipal (rectangleWire 360 65))
        botaoTexto =
            desenharTexto (-125) (-215) 0.19 white "JOGAR NOVAMENTE"
    in Pictures
        [ fundo
        , translate 0 0 painel
        , molduraExterna
        , molduraInterna
        , titulo
        , tituloResultado
        , simbolo
        , textoDescricao
        , linha
        , botaoFundo
        , botaoBorda
        , botaoTexto
        ]

-- Tela de combate

desenharArenaCombate :: Mundo -> Picture
desenharArenaCombate mundo =
    let indiceJogador = head (cartasSelecionadas mundo)
        indiceComputador = head (indicesComputador mundo)
        cartaJogador = cartas !! indiceJogador
        cartaComputador = cartas !! indiceComputador
        imagemJogador = snd (imagensCartas mundo !! indiceJogador)
        imagemComputador = snd (imagensCartas mundo !! indiceComputador)
        fundoArena = scale 0.65 0.65 (imagemArena mundo)
        titulo = desenharTexto (-110) 365 0.24 white "ARENA DE COMBATE"
        estado = estadoCombate mundo
        hpJogador = maybe (vida cartaJogador) vidaJogador estado
        hpComputador = maybe (vida cartaComputador) vidaComputador estado
        vidaTopo =
            desenharBarraVida 0 315
                hpComputador (vida cartaComputador)
        nomeComputador = desenharTexto (-100) 275 0.17
            (makeColor 1 0.35 0.35 1)
            (nomeCarta cartaComputador)
        cartaTopo =
            translate 0 105 (scale 0.9 0.9 imagemComputador)
        statusTexto =
            case estado of
                Nothing -> "Preparando o primeiro confronto..."
                Just combate
                    | combateTerminado combate ->
                        "COMBATE FINALIZADO!"
                    | otherwise ->
                        "Vez de: " ++ vezAtual combate
        status = desenharTexto (-185) (-35) 0.14 white statusTexto
        botoes =
            case estado of
                Just combate
                    | not (combateTerminado combate) ->
                        Pictures
                            [ desenharBotaoAcao (-230) (-100)
                                (makeColor 0.65 0.12 0.12 1) "ATACAR"
                            , desenharBotaoAcao 0 (-100)
                                (makeColor 0.12 0.30 0.70 1) "DEFENDER"
                            , desenharBotaoAcao 230 (-100)
                                (makeColor 0.55 0.25 0.70 1) "HABILIDADE"
                            ]
                _ -> Blank
        nomeJogador = desenharTexto (-100) (-175) 0.17
            (makeColor 0.35 1 0.45 1)
            (nomeCarta cartaJogador)
        vidaBase =
            desenharBarraVida 0 (-205)
                hpJogador (vida cartaJogador)
        cartaBase =
            translate 0 (-330) (scale 0.9 0.9 imagemJogador)
    in Pictures
        [ fundoArena
        , titulo
        , vidaTopo
        , nomeComputador
        , cartaTopo
        , status
        , botoes
        , nomeJogador
        , vidaBase
        , cartaBase
        ]

-- Menu principal

desenharBotaoMenu :: Float -> Float -> Color -> String -> Picture
desenharBotaoMenu x y cor legenda =
    let escalaTexto = 0.22
        larguraTexto =
            fromIntegral (length legenda) * 80 * escalaTexto
        sombra =
            translate x (y - 7)
                (color (makeColor 0 0 0 0.65)
                    (rectangleSolid 340 82))
        bordaDourada =
            translate x y
                (color (makeColor 0.82 0.65 0.28 1)
                    (rectangleSolid 344 86))
        fundo =
            translate x y
                (color cor (rectangleSolid 336 78))
        brilho =
            translate x (y + 34)
                (color (makeColor 1 1 1 0.13)
                    (rectangleSolid 320 3))
        contorno =
            translate x y
                (color (makeColor 1 0.88 0.55 1)
                    (rectangleWire 336 78))
        texto =
            translate (x - larguraTexto / 2) (y - 10)
                (scale escalaTexto escalaTexto
                    (color white (Text legenda)))
    in Pictures
        [ sombra
        , bordaDourada
        , fundo
        , brilho
        , contorno
        , texto
        ]

desenharMenu :: Mundo -> Picture
desenharMenu mundo =
    let fundo =
            scale 0.65 0.65 (imagemArena mundo)
        escurecimento =
            color (makeColor 0.01 0.015 0.025 0.76)
                (rectangleSolid 1200 850)
        painelSombra =
            translate 0 (-12)
                (color (makeColor 0 0 0 0.65)
                    (rectangleSolid 790 690))
        painel =
            color (makeColor 0.055 0.045 0.035 0.97)
                (rectangleSolid 760 660)
        bordaExterna =
            color (makeColor 0.85 0.65 0.25 1)
                (rectangleWire 760 660)
        bordaInterna =
            color (makeColor 0.48 0.34 0.15 1)
                (rectangleWire 740 640)
        titulo =
            desenharTexto (-285) 185 0.48
                (makeColor 1 0.78 0.30 1)
                "DUELO DE CARTAS"
        linhaTitulo =
            translate 0 85
                (color (makeColor 0.82 0.62 0.25 1)
                    (rectangleSolid 440 2))
        ornamento x =
            Pictures
                [ translate x 15
                    (color (makeColor 0.78 0.58 0.22 1)
                        (circleSolid 42))
                , translate x 15
                    (color (makeColor 0.055 0.045 0.035 0.97)
                        (circleSolid 37))
                , translate x 15
                    (color (makeColor 0.78 0.58 0.22 1)
                        (circleSolid 30))
                , translate x 15
                    (color (makeColor 0.055 0.045 0.035 0.97)
                        (circleSolid 25))
                , translate x 15
                    (color (makeColor 0.90 0.72 0.35 1)
                        (polygon
                            [(0, 18), (13, 0), (0, -18), (-13, 0)]))
                ]
        ornamentos =
            Pictures
                [ ornamento (-285)
                , ornamento 285
                ]
        botaoJogar =
            desenharBotaoMenu 0 (-45)
                (makeColor 0.10 0.38 0.19 1)
                "JOGAR"
        botaoSair =
            desenharBotaoMenu 0 (-155)
                (makeColor 0.48 0.10 0.12 1)
                "SAIR"
        rodape =
            desenharTexto (-150) (-255) 0.12
                (makeColor 0.78 0.72 0.60 1)
                "ESCOLHA SUAS CARTAS. LUTE. VENCA."
        versao =
            desenharTexto (-38) (-295) 0.09
                (greyN 0.65)
                "DUEL0 DE CARTAS"
    in Pictures
        [ fundo
        , escurecimento
        , painelSombra
        , painel
        , bordaExterna
        , bordaInterna
        , ornamentos
        , titulo
        , linhaTitulo
        , botaoJogar
        , botaoSair
        , rodape
        , versao
        ]

desenharTela :: Mundo -> Picture
desenharTela mundo =
    case telaAtual mundo of
        MenuPrincipal ->
            desenharMenu mundo
        SelecaoCartas ->
            desenharTelaSelecao mundo
        Arena ->
            desenharArena mundo

-- Tela de selecao de cartas

desenharTelaSelecao :: Mundo -> Picture
desenharTelaSelecao mundo =
    let quantidade = length (cartasSelecionadas mundo)
        corDourada = makeColor 0.90 0.70 0.30 1
        corTexto = makeColor 0.88 0.88 0.88 1
        tituloSombra =
            desenharTextoCentralizado 2 363 0.30
                (makeColor 0 0 0 0.65)
                "ESCOLHA SEUS 5 GUERREIROS"
        titulo =
            desenharTextoCentralizado 0 365 0.30
                corDourada
                "ESCOLHA SEUS 5 GUERREIROS"
        linhaTitulo =
            translate 0 285
                (color corDourada
                    (rectangleSolid 500 2))
        painelContador =
            translate 0 315
                (color (makeColor 0.08 0.09 0.13 1)
                    (rectangleSolid 250 42))
        bordaContador =
            translate 0 315
                (color (makeColor 0.65 0.49 0.22 1)
                    (rectangleWire 250 42))
        corContador =
            if quantidade == 5
                then makeColor 0.30 0.95 0.48 1
                else corTexto
        contador =
            desenharTextoCentralizado 0 315 0.16
                corContador
                ("EQUIPE: " ++ show quantidade ++ "/5")
        cartasDesenhadas =
            Pictures
                [ desenharUmaCarta mundo indice item
                | (indice, item) <- zip [0..] (imagensCartas mundo)
                ]
        aviso =
            desenharTextoCentralizado 0 (-425) 0.12
                (makeColor 0.82 0.76 0.63 1)
                (mensagem mundo)
    in Pictures
        [ tituloSombra
        , titulo
        , linhaTitulo
        , painelContador
        , bordaContador
        , contador
        , cartasDesenhadas
        , desenharBotao mundo
        , aviso
        ]

-- Verifica se o jogador clicou em uma carta

clicouNaCarta :: Float -> Float -> Int -> Bool
clicouNaCarta mouseX mouseY indice =
    let (x, y) = posicaoCarta indice
    in abs (mouseX - x) <= 95 && abs (mouseY - y) <= 135

-- Turno da inteligencia artificial

executarTurnoIA :: Carta -> Carta -> EstadoCombate -> IO EstadoCombate
executarTurnoIA cartaJogador cartaComputador estado
    | combateTerminado estado = return estado
    | vezAtual estado /= "Computador" = return estado
    | not (habilidadeComputadorUsada estado)
        && decidirUsarHabilidadeComputador cartaComputador cartaJogador estado =
            usarHabilidade Computador cartaComputador cartaJogador estado
    | otherwise =
        acaoAutomaticaComputador cartaComputador cartaJogador estado

executarAcaoJogador :: String -> Mundo -> IO Mundo
executarAcaoJogador acao mundo =
    case estadoCombate mundo of
        Nothing -> return mundo
        Just estado
            | combateTerminado estado ->
                return mundo
            | vezAtual estado /= "Jogador" ->
                return mundo
            | otherwise -> do
                let indiceJogador = head (cartasSelecionadas mundo)
                    indiceComputador = head (indicesComputador mundo)
                    cartaJogador = cartas !! indiceJogador
                    cartaComputador = cartas !! indiceComputador
                novoEstado <- case acao of
                    "ATACAR" ->
                        return
                            (executarAcao Ataque cartaJogador cartaComputador estado)
                    "DEFENDER" ->
                        return
                            (executarAcao Defender cartaJogador cartaComputador estado)
                    "HABILIDADE" ->
                        usarHabilidade Jogador cartaJogador cartaComputador estado
                    _ -> return estado
                avancarPartida
                    (mundo
                        { estadoCombate = Just novoEstado
                        , tempoPensando =
                            if not (combateTerminado novoEstado)
                                && vezAtual novoEstado == "Computador"
                                then 1.5
                                else 0
                        })

iniciarPensamento :: Mundo -> Mundo
iniciarPensamento mundo =
    mundo { tempoPensando = 1.5 }

-- Avanca para o proximo confronto

avancarPartida :: Mundo -> IO Mundo
avancarPartida mundo =
    case estadoCombate mundo of
        Nothing -> return mundo
        Just estado
            | not (combateTerminado estado) -> return mundo
            | otherwise ->
                let jogadores = cartasSelecionadas mundo
                    computadores = indicesComputador mundo
                    novosJogadores =
                        if verificarVencedor estado == "Computador"
                            || verificarVencedor estado == "Empate"
                            then drop 1 jogadores
                            else jogadores
                    novosComputadores =
                        if verificarVencedor estado == "Jogador"
                            || verificarVencedor estado == "Empate"
                            then drop 1 computadores
                            else computadores
                    vencedor = verificarVencedor estado
                in if null novosJogadores && null novosComputadores
                    then
                        return mundo
                            { cartasSelecionadas = novosJogadores
                            , indicesComputador = novosComputadores
                            , resultadoPartida = Just "Empate"
                            , mensagem = "A partida terminou empatada!"
                            , tempoPensando = 0
                            }
                    else if null novosJogadores
                        then
                            return mundo
                                { cartasSelecionadas = novosJogadores
                                , indicesComputador = novosComputadores
                                , resultadoPartida = Just "Computador"
                                , mensagem = "O COMPUTADOR venceu a partida!"
                                , tempoPensando = 0
                                }
                    else if null novosComputadores
                        then
                            return mundo
                                { cartasSelecionadas = novosJogadores
                                , indicesComputador = novosComputadores
                                , resultadoPartida = Just "Jogador"
                                , mensagem = "VOCE venceu a partida!"
                                , tempoPensando = 0
                                }
                    else do
                        iniciativaSorteada <- sortearIniciativa
                        let indiceJogador = head novosJogadores
                            indiceComputador = head novosComputadores
                            cartaJogador = cartas !! indiceJogador
                            cartaComputador = cartas !! indiceComputador
                            (hpJogador, hpComputador, habilidadeJogador, habilidadeComputador) =
                                case vencedor of
                                    "Jogador" ->
                                        ( vidaJogador estado
                                        , vida cartaComputador
                                        , habilidadeJogadorUsada estado
                                        , False
                                        )
                                    "Computador" ->
                                        ( vida cartaJogador
                                        , vidaComputador estado
                                        , False
                                        , habilidadeComputadorUsada estado
                                        )
                                    _ ->
                                        ( vida cartaJogador
                                        , vida cartaComputador
                                        , False
                                        , False
                                        )
                            novoCombate =
                                (criarCombateComVida
                                    cartaJogador
                                    cartaComputador
                                    hpJogador
                                    hpComputador
                                    iniciativaSorteada)
                                    { habilidadeJogadorUsada = habilidadeJogador
                                    , habilidadeComputadorUsada = habilidadeComputador
                                    }
                        return mundo
                            { cartasSelecionadas = novosJogadores
                            , indicesComputador = novosComputadores
                            , estadoCombate = Just novoCombate
                            , resultadoPartida = Nothing
                            , mensagem = "Proximo confronto!"
                            , tempoPensando =
                                if vezAtual novoCombate == "Computador"
                                    then 1.5
                                    else 0
                            }

-- Trata os eventos do mouse

tratarEvento :: Event -> Mundo -> IO Mundo
tratarEvento (EventKey (MouseButton LeftButton) Down _ (x, y)) mundo
    | telaAtual mundo == MenuPrincipal =
        if x >= -150 && x <= 150 && y >= -105 && y <= -35
            then
                return mundo { telaAtual = SelecaoCartas }
            else if x >= -150 && x <= 150 && y >= -215 && y <= -145
                then exitSuccess
                else return mundo

    | resultadoPartida mundo /= Nothing =
        if x >= -180 && x <= 180 && y >= -240 && y <= -170
            then
                return mundo
                    { cartasSelecionadas = []
                    , selecaoConfirmada = False
                    , indicesComputador = []
                    , estadoCombate = Nothing
                    , tempoPensando = 0
                    , resultadoPartida = Nothing
                    , telaAtual = SelecaoCartas
                    , mensagem = "Clique nas cartas para selecionar ou remover."
                    }
            else return mundo

    | selecaoConfirmada mundo =
        if y >= -135 && y <= -65
            then
                if x >= -330 && x <= -130
                    then executarAcaoJogador "ATACAR" mundo
                    else if x >= -100 && x <= 100
                        then executarAcaoJogador "DEFENDER" mundo
                        else if x >= 130 && x <= 330
                            then executarAcaoJogador "HABILIDADE" mundo
                            else return mundo
            else return mundo

    | x >= -165 && x <= 165 && y >= -400 && y <= -330 =
        if length (cartasSelecionadas mundo) == 5
            then do
                iniciativaSorteada <- sortearIniciativa
                let computador =
                        take 5
                            (filter (`notElem` cartasSelecionadas mundo)
                                (ordemComputador mundo))
                    indiceJogador = head (cartasSelecionadas mundo)
                    indiceComputador = head computador
                    cartaJogador = cartas !! indiceJogador
                    cartaComputador = cartas !! indiceComputador
                    estadoInicial =
                        criarCombate cartaJogador cartaComputador
                            iniciativaSorteada
                return mundo
                    { selecaoConfirmada = True
                    , telaAtual = Arena
                    , indicesComputador = computador
                    , estadoCombate = Just estadoInicial
                    , tempoPensando =
                        if vezAtual estadoInicial == "Computador"
                            then 1.5
                            else 0
                    , mensagem = "As duas equipes foram definidas!"
                    }
            else
                return mundo
                    { mensagem =
                        "Selecione exatamente 5 cartas antes de continuar."
                    }

    | otherwise =
        case [i | i <- [0..9], clicouNaCarta x y i] of
            [] -> return mundo
            (indice:_) ->
                if indice `elem` cartasSelecionadas mundo
                    then
                        return mundo
                            { cartasSelecionadas =
                                filter (/= indice) (cartasSelecionadas mundo)
                            , mensagem = "Carta removida da selecao."
                            }
                    else if length (cartasSelecionadas mundo) < 5
                        then
                            return mundo
                                { cartasSelecionadas =
                                    cartasSelecionadas mundo ++ [indice]
                                , mensagem = "Carta adicionada!"
                                }
                        else
                            return mundo
                                { mensagem =
                                    "Voce ja selecionou 5 cartas!"
                                }

tratarEvento _ mundo = return mundo

-- Atualiza a tela e controla o tempo de pensamento do computador

atualizarTela :: Float -> Mundo -> IO Mundo
atualizarTela tempo mundo =
    case estadoCombate mundo of
        Nothing -> return mundo
        Just estado
            | combateTerminado estado ->
                return mundo
            | vezAtual estado == "Computador"
                && tempoPensando mundo > 0 -> do
                    let novoTempo = tempoPensando mundo - tempo
                    if novoTempo <= 0
                        then do
                            let indiceJogador = head (cartasSelecionadas mundo)
                                indiceComputador = head (indicesComputador mundo)
                                cartaJogador = cartas !! indiceJogador
                                cartaComputador = cartas !! indiceComputador
                            novoEstado <- executarTurnoIA
                                cartaJogador cartaComputador estado
                            avancarPartida
                                (mundo
                                    { estadoCombate = Just novoEstado
                                    , tempoPensando = 0
                                    })
                        else
                            return mundo
                                { tempoPensando = novoTempo
                                }
            | otherwise ->
                return mundo

-- Inicializa o jogo

main :: IO ()
main = do
    imagensMaybe <- mapM (loadJuicyPNG . arquivoImagem) cartas
    arenaMaybe <- loadJuicyPNG "assets/arena.png"
    case (sequence imagensMaybe, arenaMaybe) of
        (Just imagens, Just arena) -> do
            chavesAleatorias <- mapM (\indice -> do
                chave <- randomRIO (0 :: Int, 1000000)
                return (chave, indice)) [0 .. length cartas - 1]
            let ordemSorteada = map snd (sortOn fst chavesAleatorias)
            let mundoInicial = Mundo
                    { imagensCartas = zip cartas imagens
                    , cartasSelecionadas = []
                    , selecaoConfirmada = False
                    , indicesComputador = []
                    , ordemComputador = ordemSorteada
                    , imagemArena = arena
                    , mensagem = "Clique nas cartas para selecionar ou remover."
                    , estadoCombate = Nothing
                    , tempoPensando = 0
                    , resultadoPartida = Nothing
                    , telaAtual = MenuPrincipal
                    , inventarioJogador = inventarioInicial
                    , inventarioComputador = inventarioInicial
                    }
            playIO
                (InWindow "Duelo de Cartas - Selecao" (larguraJanela, alturaJanela) (80, 40))
                (makeColor 0.06 0.07 0.10 1)
                60
                mundoInicial
                (return . desenharTela)
                tratarEvento
                atualizarTela
        _ ->
            putStrLn "Erro ao carregar as imagens. Confira assets/arena.png e assets/cartas/."
