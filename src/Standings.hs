module Standings where

import Data.List (sortBy)
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..), comparing)

import Model

-- Pontuação de jogos com vitória, empate ou derrota

pontosVVE :: Int -> Int -> Resultado -> (Int, Int)
pontosVVE v _ VenceCasa = (v, 0)
pontosVVE v _ VenceFora = (0, v)
pontosVVE _ e Empate = (e, e)

saldoVVE :: Resultado -> Int
saldoVVE VenceCasa = 1
saldoVVE VenceFora = -1
saldoVVE Empate = 0

-- Pontuação de jogos com golos

pontosGolos :: Int -> Int -> Golos -> (Int, Int)
pontosGolos v e (Golos a b)
  | a > b = (v, 0)
  | a < b = (0, v)
  | otherwise = (e, e)

saldoGolos :: Golos -> Int
saldoGolos (Golos a b) = a - b

validarGolos :: Golos -> Either Erro Golos
validarGolos (Golos a b)
  | a < 0 || b < 0 = Left (GolosNegativos a b)
  | otherwise = Right (Golos a b)

-- Classificação

classificacaoVazia :: Participante -> Classificacao
classificacaoVazia p = Classificacao p 0 0 0 0 0 0

-- Junta um jogo: pontos ganhos e saldo do ponto de vista do participante.
somarJogo :: Int -> Int -> Classificacao -> Classificacao
somarJogo pts s c
  | s > 0 = c' { vitorias = vitorias c + 1 }
  | s < 0 = c' { derrotas = derrotas c + 1 }
  | otherwise = c' { empates = empates c + 1 }
  where
    c' = c { pontos = pontos c + pts, jogos = jogos c + 1, diferenca = diferenca c + s }

resultadoPara :: Regras r -> Participante -> Partida r -> Maybe (Int, Int)
resultadoPara rs p (Partida c f (Just r))
  | pId c == pId p = Just (fst (pontuar rs r), saldo rs r)
  | pId f == pId p = Just (snd (pontuar rs r), negate (saldo rs r))
resultadoPara _ _ _ = Nothing

classificacaoDe :: Regras r -> Participante -> [Partida r] -> Classificacao
classificacaoDe rs p = foldr (uncurry somarJogo) (classificacaoVazia p) . mapMaybe (resultadoPara rs p)

-- Mais pontos primeiro; depois maior diferença; depois ordem alfabética.
desempatePadrao :: Classificacao -> Classificacao -> Ordering
desempatePadrao =
  comparing (Down . pontos) <> comparing (Down . diferenca) <> comparing (pNome . participante)

-- Mais pontos primeiro; depois mais vitórias; depois ordem alfabética.
desempatePorVitorias :: Classificacao -> Classificacao -> Ordering
desempatePorVitorias =
  comparing (Down . pontos) <> comparing (Down . vitorias) <> comparing (pNome . participante)

classificacoes :: Regras r -> [Participante] -> [Partida r] -> [Classificacao]
classificacoes rs ps js = map (\p -> classificacaoDe rs p js) ps

-- Tabela ordenada com o critério de desempate das regras.
tabela :: Regras r -> [Participante] -> [Partida r] -> [Classificacao]
tabela rs ps js = sortBy (desempate rs) (classificacoes rs ps js)

-- Estatísticas

lider :: Regras r -> [Participante] -> [Partida r] -> Maybe Classificacao
lider rs ps js = case tabela rs ps js of
  c : _ | jogos c > 0 -> Just c
  _ -> Nothing

semJogos :: [Classificacao] -> [Participante]
semJogos = map participante . filter ((== 0) . jogos)

totalPontos :: [Classificacao] -> Int
totalPontos = sum . map pontos
