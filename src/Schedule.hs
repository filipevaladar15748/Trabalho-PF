module Schedule where

import Data.List (find, tails)
import Data.Maybe (isNothing, mapMaybe)

import Model

-- Participantes

procurarParticipante :: Int -> [Participante] -> Maybe Participante
procurarParticipante i = find ((== i) . pId)

existeId :: Int -> [Participante] -> Bool
existeId i = any ((== i) . pId)

primeiroRepetido :: [Int] -> Maybe Int
primeiroRepetido [] = Nothing
primeiroRepetido (x : xs)
  | x `elem` xs = Just x
  | otherwise = primeiroRepetido xs

idsDistintos :: [Participante] -> Bool
idsDistintos = isNothing . primeiroRepetido . map pId

-- Calendário

contra :: Participante -> [Participante] -> [(Participante, Participante)]
contra x = map (\y -> (x, y))

todosContraTodos :: [Participante] -> [(Participante, Participante)]
todosContraTodos ps = concat (zipWith contra ps (drop 1 (tails ps)))

numeroPartidas :: Int -> Int
numeroPartidas n
  | n < 2 = 0
  | otherwise = n * (n - 1) `div` 2

-- Partidas

criarPartidas :: [(Participante, Participante)] -> [Partida r]
criarPartidas = map (\(a, b) -> Partida a b Nothing)

partidaJogada :: Partida r -> Bool
partidaJogada (Partida _ _ Nothing) = False
partidaJogada _ = True

contarJogadas :: [Partida r] -> Int
contarJogadas = length . filter partidaJogada

contarPorJogar :: [Partida r] -> Int
contarPorJogar = length . filter (not . partidaJogada)

envolve :: Int -> Partida r -> Bool
envolve i p = pId (casa p) == i || pId (fora p) == i

jogosDe :: Int -> [Partida r] -> [Partida r]
jogosDe i = filter (envolve i)

confronto :: Int -> Int -> Partida r -> Bool
confronto a b p = pId (casa p) == a && pId (fora p) == b

atualizar :: Int -> Int -> r -> Partida r -> Partida r
atualizar a b r p
  | confronto a b p = p { resultado = Just r }
  | otherwise = p

-- Só aceita o resultado se existir a partida da casa a contra o de fora b e ainda não tiver sido jogada.
registarResultado :: Int -> Int -> r -> [Partida r] -> Either Erro [Partida r]
registarResultado a b r ps = case find (confronto a b) ps of
  Nothing -> Left (PartidaInexistente a b)
  Just p
    | partidaJogada p -> Left (PartidaJaJogada a b)
    | otherwise -> Right (map (atualizar a b r) ps)

-- Torneio

potenciaDeDois :: Int -> Bool
potenciaDeDois 1 = True
potenciaDeDois n
  | n < 1 = False
  | even n = potenciaDeDois (n `div` 2)
  | otherwise = False

numeroValido :: Formato -> Int -> Bool
numeroValido Liga n = n >= 2
numeroValido Eliminatorias n = n >= 2 && potenciaDeDois n

-- Primeira ronda das eliminatórias: o 1.º contra o 2.º, o 3.º contra o 4.º, ...
emparelhar :: [Participante] -> [(Participante, Participante)]
emparelhar (a : b : resto) = (a, b) : emparelhar resto
emparelhar _ = []

confrontosIniciais :: Formato -> [Participante] -> [(Participante, Participante)]
confrontosIniciais Liga ps = todosContraTodos ps
confrontosIniciais Eliminatorias ps = emparelhar ps

-- Recusa número inválido de participantes e identificadores repetidos.
novoTorneio :: Formato -> Regras r -> [Participante] -> Either Erro (Torneio r)
novoTorneio f rs ps
  | not (numeroValido f (length ps)) = Left (NumeroInvalido f (length ps))
  | otherwise = case primeiroRepetido (map pId ps) of
      Just i -> Left (IdRepetido i)
      Nothing -> Right (Torneio ps (criarPartidas (confrontosIniciais f ps)) f rs)

participanteExiste :: Int -> [Participante] -> Either Erro Participante
participanteExiste i = maybe (Left (ParticipanteInexistente i)) Right . procurarParticipante i

exigirVencedor :: Torneio r -> Int -> Int -> r -> Either Erro ()
exigirVencedor t a b r
  | formato t == Eliminatorias && saldo (regras t) r == 0 = Left (EmpateEmEliminatoria a b)
  | otherwise = Right ()

registarNoTorneio :: Int -> Int -> r -> Torneio r -> Either Erro (Torneio r)
registarNoTorneio a b r t
  | a == b = Left (MesmoParticipante a)
  | otherwise = do
      _ <- participanteExiste a (participantes t)
      _ <- participanteExiste b (participantes t)
      valido <- validar (regras t) r
      _ <- exigirVencedor t a b valido
      novas <- registarResultado a b valido (partidas t)
      Right (t { partidas = novas })

vencedor :: Regras r -> Partida r -> Maybe Participante
vencedor rs (Partida c f (Just r))
  | saldo rs r > 0 = Just c
  | saldo rs r < 0 = Just f
vencedor _ _ = Nothing

vencedores :: Regras r -> [Partida r] -> [Participante]
vencedores rs = mapMaybe (vencedor rs)

-- Eliminatórias

construirBracket :: [Participante] -> Maybe Bracket
construirBracket [] = Nothing
construirBracket [p] = Just (Folha p)
construirBracket ps = case (construirBracket esq, construirBracket dir) of
  (Just e, Just d) -> Just (Jogo e d)
  _ -> Nothing
  where
    (esq, dir) = splitAt (length ps `div` 2) ps

foldBracket :: (Participante -> a) -> (a -> a -> a) -> Bracket -> a
foldBracket f _ (Folha p) = f p
foldBracket f g (Jogo e d) = g (foldBracket f g e) (foldBracket f g d)

participantesBracket :: Bracket -> [Participante]
participantesBracket = foldBracket (: []) (++)

jogosBracket :: Bracket -> Int
jogosBracket = foldBracket (const 0) (\a b -> 1 + a + b)

rondasBracket :: Bracket -> Int
rondasBracket = foldBracket (const 0) (\a b -> 1 + max a b)
