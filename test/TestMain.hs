module Main (main) where

import System.Exit (exitFailure, exitSuccess)

import DadosExemplo
import Model
import Report
import Schedule
import Standings

type Teste = (String, Bool)

semAutoconfronto :: [(Participante, Participante)] -> Bool
semAutoconfronto [] = True
semAutoconfronto ((a, b) : ps) = pId a /= pId b && semAutoconfronto ps

nomes :: [Partida r] -> [(String, String)]
nomes = map (\p -> (pNome (casa p), pNome (fora p)))

erroDe :: Either Erro a -> Maybe Erro
erroDe (Left e) = Just e
erroDe (Right _) = Nothing

nomesTabela :: [Classificacao] -> [String]
nomesTabela = map (pNome . participante)

linha :: Participante -> Int -> Int -> Classificacao
linha p pts dif = Classificacao p pts 0 0 0 0 dif

liga :: Either Erro (Torneio Resultado)
liga = novoTorneio Liga regrasPadrao participantesExemplo

ligaGolos :: Either Erro (Torneio Golos)
ligaGolos = novoTorneio Liga regrasGolos participantesExemplo

eliminatorias :: Either Erro (Torneio Golos)
eliminatorias = novoTorneio Eliminatorias regrasGolos participantesExemplo

oito :: [Participante]
oito = [Participante i ("P" ++ show i) | i <- [1 .. 8]]

testesParticipantes :: [Teste]
testesParticipantes =
  [ ("procurarParticipante existente", fmap pNome (procurarParticipante 3 participantesExemplo) == Just "Carla")
  , ("procurarParticipante inexistente", procurarParticipante 9 participantesExemplo == Nothing)
  , ("procurarParticipante lista vazia", procurarParticipante 1 [] == Nothing)
  , ("existeId existente", existeId 3 participantesExemplo)
  , ("existeId inexistente", not (existeId 9 participantesExemplo))
  , ("existeId lista vazia", not (existeId 1 []))
  , ("primeiroRepetido com repetido", primeiroRepetido [1, 2, 1] == Just 1)
  , ("primeiroRepetido sem repetidos", primeiroRepetido [1, 2, 3] == Nothing)
  , ("primeiroRepetido lista vazia", primeiroRepetido [] == Nothing)
  , ("idsDistintos nos exemplos", idsDistintos participantesExemplo)
  , ("idsDistintos com repetido", not (idsDistintos [ana, bruno, Participante 1 "Outro"]))
  , ("idsDistintos lista vazia", idsDistintos [])
  ]

testesCalendario :: [Teste]
testesCalendario =
  [ ("contra tem um confronto por participante", length (contra ana [bruno, carla]) == 2)
  , ("contra lista vazia", null (contra ana []))
  , ("calendario de 4 tem 6 partidas", length (todosContraTodos participantesExemplo) == 6)
  , ("calendario de 2 tem 1 partida", length (todosContraTodos [ana, bruno]) == 1)
  , ("calendario de 1 e vazio", null (todosContraTodos [ana]))
  , ("calendario vazio", null (todosContraTodos []))
  , ("calendario sem autoconfrontos", semAutoconfronto (todosContraTodos participantesExemplo))
  , ("calendario primeira partida", fmap (\(a, b) -> (pNome a, pNome b)) (take 1 (todosContraTodos participantesExemplo)) == [("Ana", "Bruno")])
  , ("calendario ultima partida", fmap (\(a, b) -> (pNome a, pNome b)) (drop 5 (todosContraTodos participantesExemplo)) == [("Carla", "Diogo")])
  , ("numeroPartidas 4", numeroPartidas 4 == 6)
  , ("numeroPartidas 0", numeroPartidas 0 == 0)
  , ("numeroPartidas 1", numeroPartidas 1 == 0)
  , ("numeroPartidas coincide com o calendario", length (todosContraTodos participantesExemplo) == numeroPartidas (length participantesExemplo))
  ]

testesPartidas :: [Teste]
testesPartidas =
  [ ("criarPartidas todas por jogar", contarPorJogar (criarPartidas (todosContraTodos participantesExemplo) :: [Partida Resultado]) == 6)
  , ("criarPartidas nenhuma jogada", contarJogadas (criarPartidas (todosContraTodos participantesExemplo) :: [Partida Golos]) == 0)
  , ("contarJogadas dos exemplos", contarJogadas partidasExemplo == 4)
  , ("contarPorJogar dos exemplos", contarPorJogar partidasExemplo == 2)
  , ("contarJogadas com golos", contarJogadas partidasGolos == 4)
  , ("contarJogadas lista vazia", contarJogadas ([] :: [Partida Resultado]) == 0)
  , ("contarPorJogar lista vazia", contarPorJogar ([] :: [Partida Resultado]) == 0)
  , ("partidaJogada sem resultado", not (partidaJogada (Partida ana bruno (Nothing :: Maybe Resultado))))
  , ("partidaJogada com resultado", partidaJogada (Partida ana bruno (Just Empate)))
  , ("partidaJogada com golos", partidaJogada (Partida ana bruno (Just (Golos 0 0))))
  , ("jogosDe Ana tem 3", length (jogosDe 1 partidasExemplo) == 3)
  , ("jogosDe inexistente", null (jogosDe 9 partidasExemplo))
  , ("confronto certo", confronto 1 2 (Partida ana bruno (Nothing :: Maybe Resultado)))
  , ("confronto ordem trocada", not (confronto 2 1 (Partida ana bruno (Nothing :: Maybe Resultado))))
  , ("atualizar a partida certa", fmap resultado (take 1 (map (atualizar 1 2 Empate) [Partida ana bruno Nothing])) == [Just Empate])
  , ("atualizar outra partida nao muda", atualizar 3 4 Empate (Partida ana bruno Nothing) == Partida ana bruno Nothing)
  ]

testesRegisto :: [Teste]
testesRegisto =
  [ ("registarResultado valido", fmap contarJogadas (registarResultado 2 4 Empate partidasExemplo) == Right 5)
  , ("registarResultado ja jogada", registarResultado 1 2 VenceFora partidasExemplo == Left (PartidaJaJogada 1 2))
  , ("registarResultado ordem trocada", registarResultado 4 2 Empate partidasExemplo == Left (PartidaInexistente 4 2))
  , ("registarResultado inexistente", registarResultado 8 9 Empate partidasExemplo == Left (PartidaInexistente 8 9))
  , ("registarResultado lista vazia", registarResultado 1 2 Empate [] == Left (PartidaInexistente 1 2))
  , ("registarResultado preserva ordem", fmap nomes (registarResultado 2 4 Empate partidasExemplo) == Right (nomes partidasExemplo))
  , ("registarResultado guarda o resultado", fmap (map resultado) (registarResultado 2 4 Empate partidasExemplo) == Right (map resultado (take 4 partidasExemplo) ++ [Just Empate, Nothing]))
  , ("registarResultado com golos", fmap contarJogadas (registarResultado 3 4 (Golos 1 0) partidasGolos) == Right 5)
  , ("registarResultado com golos ja jogada", registarResultado 1 2 (Golos 0 1) partidasGolos == Left (PartidaJaJogada 1 2))
  , ("validarGolos validos", validarGolos (Golos 2 1) == Right (Golos 2 1))
  , ("validarGolos zero", validarGolos (Golos 0 0) == Right (Golos 0 0))
  , ("validarGolos negativo em casa", validarGolos (Golos (-1) 0) == Left (GolosNegativos (-1) 0))
  , ("validarGolos negativo fora", validarGolos (Golos 1 (-2)) == Left (GolosNegativos 1 (-2)))
  ]

testesPontuacao :: [Teste]
testesPontuacao =
  [ ("pontosVVE vence a casa", pontosVVE 3 1 VenceCasa == (3, 0))
  , ("pontosVVE vence o de fora", pontosVVE 3 1 VenceFora == (0, 3))
  , ("pontosVVE empate", pontosVVE 3 1 Empate == (1, 1))
  , ("pontosVVE outras regras", pontosVVE 2 1 VenceCasa == (2, 0))
  , ("saldoVVE vence a casa", saldoVVE VenceCasa == 1)
  , ("saldoVVE vence o de fora", saldoVVE VenceFora == -1)
  , ("saldoVVE empate", saldoVVE Empate == 0)
  , ("pontosGolos vence a casa", pontosGolos 3 1 (Golos 2 1) == (3, 0))
  , ("pontosGolos vence o de fora", pontosGolos 3 1 (Golos 0 4) == (0, 3))
  , ("pontosGolos empate", pontosGolos 3 1 (Golos 2 2) == (1, 1))
  , ("saldoGolos", saldoGolos (Golos 1 4) == -3)
  ]

testesClassificacao :: [Teste]
testesClassificacao =
  [ ("resultadoPara da casa", resultadoPara regrasPadrao ana (Partida ana bruno (Just VenceCasa)) == Just (3, 1))
  , ("resultadoPara de fora", resultadoPara regrasPadrao bruno (Partida ana bruno (Just VenceCasa)) == Just (0, -1))
  , ("resultadoPara por jogar", resultadoPara regrasPadrao ana (Partida ana bruno Nothing) == Nothing)
  , ("resultadoPara sem envolvimento", resultadoPara regrasPadrao carla (Partida ana bruno (Just Empate)) == Nothing)
  , ("classificacaoDe Ana", classificacaoDe regrasPadrao ana partidasExemplo == Classificacao ana 4 3 1 1 1 0)
  , ("classificacaoDe Bruno", classificacaoDe regrasPadrao bruno partidasExemplo == Classificacao bruno 1 2 0 1 1 (-1))
  , ("classificacaoDe Carla", classificacaoDe regrasPadrao carla partidasExemplo == Classificacao carla 2 2 0 2 0 0)
  , ("classificacaoDe Diogo", classificacaoDe regrasPadrao diogo partidasExemplo == Classificacao diogo 3 1 1 0 0 1)
  , ("classificacaoDe sem jogos", classificacaoDe regrasPadrao eva partidasExemplo == classificacaoVazia eva)
  , ("classificacaoDe lista vazia", classificacaoDe regrasPadrao ana [] == classificacaoVazia ana)
  , ("classificacaoDe outras regras", pontos (classificacaoDe regrasAlternativas ana partidasExemplo) == 3)
  , ("classificacaoDe golos Ana", classificacaoDe regrasGolos ana partidasGolos == Classificacao ana 4 3 1 1 1 (-1))
  , ("classificacaoDe golos Diogo", classificacaoDe regrasGolos diogo partidasGolos == Classificacao diogo 3 1 1 0 0 3)
  , ("classificacoes tem uma linha por participante", length (classificacoes regrasPadrao participantesExemplo partidasExemplo) == 4)
  , ("classificacoes sem participantes", null (classificacoes regrasPadrao [] partidasExemplo))
  ]

testesDesempate :: [Teste]
testesDesempate =
  [ ("desempate mais pontos primeiro", desempatePadrao (linha ana 5 0) (linha bruno 3 9) == LT)
  , ("desempate pela diferenca", desempatePadrao (linha ana 3 1) (linha bruno 3 2) == GT)
  , ("desempate pelo nome", desempatePadrao (linha ana 3 1) (linha bruno 3 1) == LT)
  , ("desempate iguais", desempatePadrao (linha ana 3 1) (linha ana 3 1) == EQ)
  , ("desempatePorVitorias mais vitorias primeiro", desempatePorVitorias (Classificacao ana 3 3 1 0 2 0) (Classificacao bruno 3 3 0 3 0 5) == LT)
  , ("desempatePorVitorias ignora a diferenca", desempatePorVitorias (Classificacao ana 3 3 0 3 0 5) (Classificacao bruno 3 3 1 0 2 0) == GT)
  , ("desempatePorVitorias pelo nome", desempatePorVitorias (Classificacao ana 3 3 1 0 2 0) (Classificacao bruno 3 3 1 0 2 0) == LT)
  , ("tabela 3 pontos", nomesTabela (tabela regrasPadrao participantesExemplo partidasExemplo) == ["Ana", "Diogo", "Carla", "Bruno"])
  , ("tabela 2 pontos", nomesTabela (tabela regrasAlternativas participantesExemplo partidasExemplo) == ["Ana", "Diogo", "Carla", "Bruno"])
  , ("tabela golos", nomesTabela (tabela regrasGolos participantesExemplo partidasGolos) == ["Ana", "Diogo", "Carla", "Bruno"])
  , ("tabela pontos iguais pela diferenca", nomesTabela (tabela regrasGolosDif participantesExemplo partidasGolos) == ["Carla", "Ana", "Diogo", "Bruno"])
  , ("tabela pontos iguais pelas vitorias", nomesTabela (tabela regrasGolosVit participantesExemplo partidasGolos) == ["Ana", "Carla", "Diogo", "Bruno"])
  , ("tabela sem jogos fica por nome", nomesTabela (tabela regrasPadrao participantesExemplo []) == ["Ana", "Bruno", "Carla", "Diogo"])
  , ("tabela tem todos", length (tabela regrasPadrao participantesExemplo partidasExemplo) == 4)
  , ("tabela sem participantes", null (tabela regrasPadrao [] partidasExemplo))
  ]

testesEstatisticas :: [Teste]
testesEstatisticas =
  [ ("lider dos exemplos", fmap (pNome . participante) (lider regrasPadrao participantesExemplo partidasExemplo) == Just "Ana")
  , ("lider sem jogos", lider regrasPadrao participantesExemplo [] == Nothing)
  , ("lider sem participantes", lider regrasPadrao [] partidasExemplo == Nothing)
  , ("lider com outras regras", fmap (pNome . participante) (lider regrasGolosVit participantesExemplo partidasGolos) == Just "Ana")
  , ("semJogos encontra a Eva", fmap pNome (semJogos (classificacoes regrasPadrao (participantesExemplo ++ [eva]) partidasExemplo)) == ["Eva"])
  , ("semJogos nenhum", null (semJogos (classificacoes regrasPadrao participantesExemplo partidasExemplo)))
  , ("semJogos lista vazia", null (semJogos []))
  , ("totalPontos dos exemplos", totalPontos (classificacoes regrasPadrao participantesExemplo partidasExemplo) == 10)
  , ("totalPontos lista vazia", totalPontos [] == 0)
  ]

testesTorneio :: [Teste]
testesTorneio =
  [ ("potenciaDeDois 1, 2, 4 e 8", potenciaDeDois 1 && potenciaDeDois 2 && potenciaDeDois 4 && potenciaDeDois 8)
  , ("potenciaDeDois 0, 3 e 6", not (potenciaDeDois 0 || potenciaDeDois 3 || potenciaDeDois 6))
  , ("emparelhar 4", length (emparelhar participantesExemplo) == 2)
  , ("emparelhar 3 deixa um de fora", length (emparelhar [ana, bruno, carla]) == 1)
  , ("emparelhar vazio", null (emparelhar []))
  , ("liga criada", fmap formato liga == Right Liga)
  , ("liga com 6 por jogar", fmap (contarPorJogar . partidas) liga == Right 6)
  , ("liga sem jogadas", fmap (contarJogadas . partidas) liga == Right 0)
  , ("liga com id repetido", erroDe (novoTorneio Liga regrasPadrao [ana, bruno, Participante 1 "Outra"]) == Just (IdRepetido 1))
  , ("liga com 1 participante", erroDe (novoTorneio Liga regrasPadrao [ana]) == Just (NumeroInvalido Liga 1))
  , ("liga sem participantes", erroDe (novoTorneio Liga regrasPadrao []) == Just (NumeroInvalido Liga 0))
  , ("eliminatorias com 4 tem 2 partidas", fmap (length . partidas) eliminatorias == Right 2)
  , ("eliminatorias com 3", erroDe (novoTorneio Eliminatorias regrasGolos [ana, bruno, carla]) == Just (NumeroInvalido Eliminatorias 3))
  , ("registarNoTorneio valido", fmap (contarJogadas . partidas) (liga >>= registarNoTorneio 1 2 VenceCasa) == Right 1)
  , ("registarNoTorneio duas partidas", fmap (contarJogadas . partidas) (liga >>= registarNoTorneio 1 2 VenceCasa >>= registarNoTorneio 3 4 Empate) == Right 2)
  , ("registarNoTorneio segundo inexistente", erroDe (liga >>= registarNoTorneio 1 9 VenceCasa) == Just (ParticipanteInexistente 9))
  , ("registarNoTorneio primeiro inexistente", erroDe (liga >>= registarNoTorneio 9 1 VenceCasa) == Just (ParticipanteInexistente 9))
  , ("registarNoTorneio mesmo participante", erroDe (liga >>= registarNoTorneio 1 1 Empate) == Just (MesmoParticipante 1))
  , ("registarNoTorneio repetido", erroDe (liga >>= registarNoTorneio 1 2 VenceCasa >>= registarNoTorneio 1 2 Empate) == Just (PartidaJaJogada 1 2))
  , ("registarNoTorneio ordem trocada", erroDe (liga >>= registarNoTorneio 2 1 Empate) == Just (PartidaInexistente 2 1))
  , ("registarNoTorneio nas eliminatorias", erroDe (eliminatorias >>= registarNoTorneio 1 3 (Golos 1 0)) == Just (PartidaInexistente 1 3))
  , ("registarNoTorneio liga aceita empate", fmap (contarJogadas . partidas) (liga >>= registarNoTorneio 1 2 Empate) == Right 1)
  , ("registarNoTorneio eliminatorias recusa empate", erroDe (eliminatorias >>= registarNoTorneio 1 2 (Golos 1 1)) == Just (EmpateEmEliminatoria 1 2))
  , ("registarNoTorneio eliminatorias aceita vencedor", fmap (contarJogadas . partidas) (eliminatorias >>= registarNoTorneio 1 2 (Golos 2 1)) == Right 1)
  , ("registarNoTorneio erro anterior segue", erroDe (novoTorneio Liga regrasPadrao [ana] >>= registarNoTorneio 1 2 Empate) == Just (NumeroInvalido Liga 1))
  , ("registarNoTorneio golos validos", fmap (contarJogadas . partidas) (ligaGolos >>= registarNoTorneio 1 2 (Golos 3 1)) == Right 1)
  , ("registarNoTorneio golos negativos", erroDe (ligaGolos >>= registarNoTorneio 1 2 (Golos (-1) 0)) == Just (GolosNegativos (-1) 0))
  , ("registarNoTorneio golos partida ja jogada", erroDe (ligaGolos >>= registarNoTorneio 1 2 (Golos 3 1) >>= registarNoTorneio 1 2 (Golos 0 0)) == Just (PartidaJaJogada 1 2))
  ]

testesVencedores :: [Teste]
testesVencedores =
  [ ("validar das regras de golos", validar regrasGolos (Golos (-1) 0) == Left (GolosNegativos (-1) 0))
  , ("validar das regras de vitoria e derrota", validar regrasPadrao Empate == Right Empate)
  , ("vencedor em casa", vencedor regrasGolos (Partida ana bruno (Just (Golos 2 1))) == Just ana)
  , ("vencedor de fora", vencedor regrasGolos (Partida ana bruno (Just (Golos 0 1))) == Just bruno)
  , ("vencedor em empate", vencedor regrasGolos (Partida ana bruno (Just (Golos 1 1))) == Nothing)
  , ("vencedor por jogar", vencedor regrasGolos (Partida ana bruno Nothing) == Nothing)
  , ("vencedor com vitoria e derrota", vencedor regrasPadrao (Partida ana bruno (Just VenceFora)) == Just bruno)
  , ("vencedores da primeira ronda", fmap (map pNome . (\t -> vencedores (regras t) (partidas t))) (eliminatorias >>= registarNoTorneio 1 2 (Golos 2 1) >>= registarNoTorneio 3 4 (Golos 0 1)) == Right ["Ana", "Diogo"])
  , ("vencedores sem partidas jogadas", null (vencedores regrasGolos (criarPartidas (todosContraTodos participantesExemplo))))
  , ("vencedores ignora empates", map pNome (vencedores regrasGolos partidasGolos) == ["Ana", "Diogo"])
  ]

testesReport :: [Teste]
testesReport =
  [ ("cabecalho", cabecalho "Teste" == "== Teste ==")
  , ("textoResultado por jogar", textoResultado Nothing == "por jogar")
  , ("textoResultado vence a casa", textoResultado (Just VenceCasa) == "vence a casa")
  , ("textoResultado vence o de fora", textoResultado (Just VenceFora) == "vence o de fora")
  , ("textoResultado empate", textoResultado (Just Empate) == "empate")
  , ("textoGolos por jogar", textoGolos Nothing == "por jogar")
  , ("textoGolos com golos", textoGolos (Just (Golos 2 0)) == "2-0")
  , ("linhaPartida", linhaPartida textoResultado (Partida ana bruno (Just Empate)) == "Ana vs Bruno: empate")
  , ("linhaConfronto", linhaConfronto (ana, bruno) == "Ana vs Bruno")
  , ("linhaContagem", linhaContagem partidasExemplo == "Jogadas: 4, por jogar: 2")
  , ("linhaClassificacao", linhaClassificacao (Classificacao ana 4 3 1 1 1 0) == "Ana: 4 pts, 3J 1V 1E 1D, dif 0")
  , ("textoErro participante inexistente", textoErro (ParticipanteInexistente 9) == "participante 9 nao existe")
  , ("textoErro mesmo participante", textoErro (MesmoParticipante 1) == "participante 1 contra si proprio")
  , ("textoErro partida inexistente", textoErro (PartidaInexistente 1 5) == "partida 1 vs 5 nao existe")
  , ("textoErro partida ja jogada", textoErro (PartidaJaJogada 1 2) == "partida 1 vs 2 ja foi jogada")
  , ("textoErro id repetido", textoErro (IdRepetido 1) == "identificador 1 repetido")
  , ("textoErro numero invalido", textoErro (NumeroInvalido Liga 1) == "Liga nao aceita 1 participantes")
  , ("textoErro golos negativos", textoErro (GolosNegativos (-1) 0) == "golos negativos, -1 e 0")
  , ("textoErro empate em eliminatoria", textoErro (EmpateEmEliminatoria 1 2) == "empate nao permitido na partida 1 vs 2")
  , ("textoRegisto aceite", textoRegisto (registarResultado 2 4 Empate partidasExemplo) == "aceite, 5 jogadas")
  , ("textoRegisto recusado", textoRegisto (registarResultado 1 2 Empate partidasExemplo) == "recusado, partida 1 vs 2 ja foi jogada")
  , ("textoTorneio aceite", textoTorneio liga == "aceite, 4 participantes e 6 partidas por jogar")
  , ("textoTorneio recusado", textoTorneio (novoTorneio Liga regrasPadrao [ana]) == "recusado, Liga nao aceita 1 participantes")
  , ("textoLider sem lider", textoLider Nothing == "Lider: ainda nao ha")
  , ("textoLider com lider", textoLider (lider regrasPadrao participantesExemplo partidasExemplo) == "Lider: Ana com 4 pts")
  , ("textoNomes vazio", textoNomes [] == "ninguem")
  , ("textoNomes varios", textoNomes [ana, bruno] == "Ana, Bruno")
  , ("textoVencedores", textoVencedores (Right [ana, diogo]) == "Ana, Diogo")
  , ("textoVencedores recusado", textoVencedores (Left (MesmoParticipante 1)) == "recusado, participante 1 contra si proprio")
  , ("desenharBracket", desenharBracket 0 (Jogo (Folha ana) (Folha bruno)) == ["jogo", "  Ana", "  Bruno"])
  , ("desenharBracket de uma folha", desenharBracket 0 (Folha ana) == ["Ana"])
  ]

testesBracket :: [Teste]
testesBracket =
  [ ("construirBracket vazio", construirBracket [] == Nothing)
  , ("construirBracket 1", construirBracket [ana] == Just (Folha ana))
  , ("construirBracket 4", construirBracket participantesExemplo == Just (Jogo (Jogo (Folha ana) (Folha bruno)) (Jogo (Folha carla) (Folha diogo))))
  , ("participantesBracket preserva ordem", fmap participantesBracket (construirBracket participantesExemplo) == Just participantesExemplo)
  , ("jogosBracket 4", fmap jogosBracket (construirBracket participantesExemplo) == Just 3)
  , ("rondasBracket 4", fmap rondasBracket (construirBracket participantesExemplo) == Just 2)
  , ("rondasBracket 8", fmap rondasBracket (construirBracket oito) == Just 3)
  , ("jogosBracket 8", fmap jogosBracket (construirBracket oito) == Just 7)
  , ("jogosBracket de uma folha", jogosBracket (Folha ana) == 0)
  , ("foldBracket conta folhas", fmap (foldBracket (const (1 :: Int)) (+)) (construirBracket oito) == Just 8)
  , ("foldBracket soma identificadores", fmap (foldBracket pId (+)) (construirBracket participantesExemplo) == Just 10)
  , ("foldBracket de uma folha", foldBracket pNome (++) (Folha ana) == "Ana")
  ]

testes :: [Teste]
testes = concat
  [ testesParticipantes, testesCalendario, testesPartidas, testesRegisto
  , testesPontuacao, testesClassificacao, testesDesempate, testesEstatisticas
  , testesTorneio, testesVencedores, testesBracket, testesReport
  ]

main :: IO ()
main = do
  let falhas = [nome | (nome, ok) <- testes, not ok]
  mapM_ (\n -> putStrLn ("FALHOU: " ++ n)) falhas
  putStrLn (show (length testes - length falhas) ++ "/" ++ show (length testes) ++ " testes passaram")
  if null falhas then exitSuccess else exitFailure
