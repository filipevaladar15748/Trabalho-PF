# Gestor de Torneios Genérico

Trabalho prático de Programação Funcional.

## Equipa

| Nome | Número |
|------|--------|
| Luís Esteves | 2024157516 |
| Afonso Fontinha | 2025169335 |
| Filipe Valadar | 2025169307 |

## Descrição

Gestão de torneios de qualquer jogo. O que é comum a todos os torneios, como
participantes, partidas, calendário, classificação e eliminatórias, está
separado do que é específico de cada jogo: pontuação, desempate e validação.

Uma partida é do tipo `Partida r`, onde `r` é o tipo de resultado do jogo. As
regras de um jogo são um valor `Regras r` com quatro funções: os pontos que cada
resultado dá, o saldo do resultado, que diz quem ganhou e por quanto, o critério de
desempate e a validação dos resultados do jogo. Para mudar de jogo basta mudar as regras.

Há dois tipos de resultado de exemplo:

- `Resultado`: vitória da casa, vitória de fora ou empate;
- `Golos`: golos da casa e golos de fora.

## Funcionalidades da Fase 1

- Modelo genérico: `Partida r`, `Regras r`, `Classificacao`, `Bracket`, `Torneio r`.
- Pesquisa de participantes e validação de identificadores repetidos.
- Calendário todos contra todos.
- Registo de resultados, que recusa partidas inexistentes ou já jogadas.
- Contagem de partidas jogadas e por jogar.
- Pontuação por pattern matching para os dois tipos de resultado.
- Classificação de cada participante com pontos, jogos, vitórias, empates,
  derrotas e diferença, e tabela ordenada pelo critério de desempate.
- Criação validada de torneios em liga ou eliminatórias.
- Árvore de eliminatórias construída recursivamente.

## Funcionalidades da Fase 2

- Erros explícitos com `Either Erro`: participante inexistente, participante
  contra si próprio, partida inexistente ou já jogada, identificador repetido,
  número de participantes inválido, golos negativos e empate em eliminatórias.
- Registo de resultados num torneio, validando participantes, resultado pelas
  regras do jogo e partida, com `do` no `Either`.
- Eliminatórias recusam empates, e `vencedor`/`vencedores` dizem quem passa.
- Pipelines com `map`, `filter`, `find`, `any`, folds e composição.
- Classificação como `foldr` sobre os resultados do participante.
- Desempate composto com `comparing` e `<>`, com dois critérios disponíveis:
  diferença ou vitórias.
- Estatísticas: líder, participantes sem jogos e total de pontos.
- `foldBracket`, uma fold sobre a árvore de eliminatórias.
- `Report.hs` com todo o texto da apresentação, ficando o `Main` só com IO.

## Estrutura

```
.
├── README.md
├── cabal.project
├── gestor-torneios.cabal
├── src/
│   ├── Model.hs
│   ├── Schedule.hs
│   ├── Standings.hs
│   ├── Report.hs
│   └── DadosExemplo.hs
├── app/
│   └── Main.hs
├── test/
│   └── TestMain.hs
├── data/
└── docs/
```

- `Model.hs`: tipos do domínio.
- `Schedule.hs`: participantes, calendário, partidas, criação de torneios e eliminatórias.
- `Standings.hs`: pontuação, classificação, desempate e estatísticas.
- `Report.hs`: transformação de resultados e erros em texto, sem IO.
- `DadosExemplo.hs`: dados de demonstração para os dois tipos de resultado.
- `Main.hs`: demonstração, único módulo com IO.

## Compilar e executar

Com GHC, na raiz do projeto:

```
ghc -isrc app/Main.hs -o gestor-torneios
./gestor-torneios
```

Com Cabal:

```
cabal run gestor-torneios
```

## Testes

```
ghc -isrc test/TestMain.hs -o testes
./testes
```

ou:

```
cabal test
```

## Evolução da Fase 1 para a Fase 2

| Tema | Fase 1 | Fase 2 |
|------|--------|--------|
| Pesquisa e contagens | recursão explícita | `find`, `any`, `filter`, `length` |
| Calendário | recursão com `contra` | `zipWith`, `tails`, `map` |
| Classificação | recursão sobre as partidas | `foldr` com `mapMaybe` |
| Tabela | insertion sort próprio | `sortBy` com o desempate das regras |
| Desempate | guards | `comparing` composto com `<>` |
| Erros | `Maybe` | `Either Erro` com `do` |
| Eliminatórias | recursão por função | `foldBracket` |
| Apresentação | texto no `Main` | texto em `Report.hs` |

A recursão mantém-se onde é a forma mais clara: construção do bracket,
`emparelhar`, `potenciaDeDois` e `primeiroRepetido`.

## Próximas fases

- Fase 3: leitura de CSV, parsing, menu textual e relatórios.
