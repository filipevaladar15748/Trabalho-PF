module Main (main) where

import System.IO (hSetEncoding, stdout, utf8)

import DadosExemplo
import Model
import Report
import Schedule
import Standings

titulo :: String -> IO ()
titulo t = putStrLn "" >> putStrLn (cabecalho t)

tabelaTexto :: Regras r -> [Participante] -> [Partida r] -> [String]
tabelaTexto rs ps = map linhaClassificacao . tabela rs ps

main :: IO ()
main = do
  hSetEncoding stdout utf8

  titulo "Calendario"
  mapM_ (putStrLn . linhaConfronto) (todosContraTodos participantesExemplo)

  titulo "Partidas com vitoria, empate ou derrota"
  mapM_ (putStrLn . linhaPartida textoResultado) partidasExemplo
  putStrLn (linhaContagem partidasExemplo)

  titulo "Partidas com golos"
  mapM_ (putStrLn . linhaPartida textoGolos) partidasGolos
  putStrLn (linhaContagem partidasGolos)

  titulo "Registo de resultados"
  putStrLn ("Bruno vs Diogo, empate: " ++ textoRegisto (registarResultado 2 4 Empate partidasExemplo))
  putStrLn ("Ana vs Bruno outra vez: " ++ textoRegisto (registarResultado 1 2 VenceFora partidasExemplo))
  putStrLn ("Ana vs Eva: " ++ textoRegisto (registarResultado 1 5 Empate partidasExemplo))
  putStrLn ("Bruno vs Diogo, 1-2: " ++ textoRegisto (registarResultado 2 4 (Golos 1 2) partidasGolos))

  titulo "Classificacao com 3 pontos por vitoria"
  mapM_ putStrLn (tabelaTexto regrasPadrao participantesExemplo partidasExemplo)

  titulo "Classificacao com 2 pontos por vitoria"
  mapM_ putStrLn (tabelaTexto regrasAlternativas participantesExemplo partidasExemplo)

  titulo "Classificacao com golos"
  mapM_ putStrLn (tabelaTexto regrasGolos participantesExemplo partidasGolos)

  titulo "Pontos iguais, desempate pela diferenca"
  mapM_ putStrLn (tabelaTexto regrasGolosDif participantesExemplo partidasGolos)

  titulo "Pontos iguais, desempate pelas vitorias"
  mapM_ putStrLn (tabelaTexto regrasGolosVit participantesExemplo partidasGolos)

  titulo "Estatisticas"
  putStrLn (textoLider (lider regrasPadrao participantesExemplo partidasExemplo))
  putStrLn (textoLider (lider regrasPadrao participantesExemplo []))
  putStrLn ("Sem jogos: " ++ textoNomes (semJogos (classificacoes regrasPadrao (participantesExemplo ++ [eva]) partidasExemplo)))
  putStrLn ("Total de pontos: " ++ show (totalPontos (classificacoes regrasPadrao participantesExemplo partidasExemplo)))

  titulo "Criacao de torneios"
  let liga = novoTorneio Liga regrasPadrao participantesExemplo
      ligaGolos = novoTorneio Liga regrasGolos participantesExemplo
  putStrLn ("Liga com 4: " ++ textoTorneio liga)
  putStrLn ("Liga com id repetido: " ++ textoTorneio (novoTorneio Liga regrasPadrao [ana, bruno, Participante 1 "Outra"]))
  putStrLn ("Liga com 1: " ++ textoTorneio (novoTorneio Liga regrasPadrao [ana]))
  putStrLn ("Eliminatorias com 4: " ++ textoTorneio (novoTorneio Eliminatorias regrasGolos participantesExemplo))
  putStrLn ("Eliminatorias com 3: " ++ textoTorneio (novoTorneio Eliminatorias regrasGolos [ana, bruno, carla]))

  titulo "Registo no torneio"
  putStrLn ("Ana vs Bruno, vence a casa: " ++ textoTorneio (liga >>= registarNoTorneio 1 2 VenceCasa))
  putStrLn ("Ana vs Bruno duas vezes: " ++ textoTorneio (liga >>= registarNoTorneio 1 2 VenceCasa >>= registarNoTorneio 1 2 Empate))
  putStrLn ("Ana contra Ana: " ++ textoTorneio (liga >>= registarNoTorneio 1 1 Empate))
  putStrLn ("Participante 9: " ++ textoTorneio (liga >>= registarNoTorneio 1 9 Empate))
  putStrLn ("Golos 3-1: " ++ textoTorneio (ligaGolos >>= registarNoTorneio 1 2 (Golos 3 1)))
  putStrLn ("Golos negativos: " ++ textoTorneio (ligaGolos >>= registarNoTorneio 1 2 (Golos (-1) 0)))

  titulo "Eliminatorias"
  let eliminatorias = novoTorneio Eliminatorias regrasGolos participantesExemplo
      primeiraRonda = eliminatorias >>= registarNoTorneio 1 2 (Golos 2 1) >>= registarNoTorneio 3 4 (Golos 0 1)
  putStrLn ("Empate 1-1: " ++ textoTorneio (eliminatorias >>= registarNoTorneio 1 2 (Golos 1 1)))
  putStrLn ("Ana vs Bruno 2-1 e Carla vs Diogo 0-1: " ++ textoTorneio primeiraRonda)
  putStrLn ("Vencedores: " ++ textoVencedores (fmap (\t -> vencedores (regras t) (partidas t)) primeiraRonda))

  titulo "Arvore de eliminatorias"
  case construirBracket participantesExemplo of
    Nothing -> putStrLn "Sem participantes"
    Just b -> do
      mapM_ putStrLn (desenharBracket 0 b)
      putStrLn ("Jogos: " ++ show (jogosBracket b) ++ ", rondas: " ++ show (rondasBracket b))
