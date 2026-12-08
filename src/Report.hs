module Report where

import Data.List (intercalate)

import Model
import Schedule

cabecalho :: String -> String
cabecalho t = "== " ++ t ++ " =="

textoResultado :: Maybe Resultado -> String
textoResultado Nothing = "por jogar"
textoResultado (Just VenceCasa) = "vence a casa"
textoResultado (Just VenceFora) = "vence o de fora"
textoResultado (Just Empate) = "empate"

textoGolos :: Maybe Golos -> String
textoGolos Nothing = "por jogar"
textoGolos (Just (Golos a b)) = show a ++ "-" ++ show b

linhaPartida :: (Maybe r -> String) -> Partida r -> String
linhaPartida mostrar p = pNome (casa p) ++ " vs " ++ pNome (fora p) ++ ": " ++ mostrar (resultado p)

linhaConfronto :: (Participante, Participante) -> String
linhaConfronto (a, b) = pNome a ++ " vs " ++ pNome b

linhaContagem :: [Partida r] -> String
linhaContagem ps = "Jogadas: " ++ show (contarJogadas ps) ++ ", por jogar: " ++ show (contarPorJogar ps)

linhaClassificacao :: Classificacao -> String
linhaClassificacao c =
  pNome (participante c) ++ ": " ++ show (pontos c) ++ " pts, "
    ++ show (jogos c) ++ "J " ++ show (vitorias c) ++ "V "
    ++ show (empates c) ++ "E " ++ show (derrotas c) ++ "D, dif "
    ++ show (diferenca c)

textoErro :: Erro -> String
textoErro (ParticipanteInexistente i) = "participante " ++ show i ++ " nao existe"
textoErro (MesmoParticipante i) = "participante " ++ show i ++ " contra si proprio"
textoErro (PartidaInexistente a b) = "partida " ++ show a ++ " vs " ++ show b ++ " nao existe"
textoErro (PartidaJaJogada a b) = "partida " ++ show a ++ " vs " ++ show b ++ " ja foi jogada"
textoErro (IdRepetido i) = "identificador " ++ show i ++ " repetido"
textoErro (NumeroInvalido f n) = show f ++ " nao aceita " ++ show n ++ " participantes"
textoErro (GolosNegativos a b) = "golos negativos, " ++ show a ++ " e " ++ show b
textoErro (EmpateEmEliminatoria a b) = "empate nao permitido na partida " ++ show a ++ " vs " ++ show b

textoRegisto :: Either Erro [Partida r] -> String
textoRegisto (Left e) = "recusado, " ++ textoErro e
textoRegisto (Right ps) = "aceite, " ++ show (contarJogadas ps) ++ " jogadas"

textoTorneio :: Either Erro (Torneio r) -> String
textoTorneio (Left e) = "recusado, " ++ textoErro e
textoTorneio (Right t) =
  "aceite, " ++ show (length (participantes t)) ++ " participantes e "
    ++ show (contarPorJogar (partidas t)) ++ " partidas por jogar"

textoLider :: Maybe Classificacao -> String
textoLider Nothing = "Lider: ainda nao ha"
textoLider (Just c) = "Lider: " ++ pNome (participante c) ++ " com " ++ show (pontos c) ++ " pts"

textoNomes :: [Participante] -> String
textoNomes [] = "ninguem"
textoNomes ps = intercalate ", " (map pNome ps)

textoVencedores :: Either Erro [Participante] -> String
textoVencedores (Left e) = "recusado, " ++ textoErro e
textoVencedores (Right ps) = textoNomes ps

desenharBracket :: Int -> Bracket -> [String]
desenharBracket n (Folha p) = [replicate (2 * n) ' ' ++ pNome p]
desenharBracket n (Jogo e d) =
  (replicate (2 * n) ' ' ++ "jogo") : desenharBracket (n + 1) e ++ desenharBracket (n + 1) d
