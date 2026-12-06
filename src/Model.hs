module Model where

data Participante = Participante
  { pId :: Int
  , pNome :: String
  } deriving (Eq, Show)

-- Resultado de jogos sem marcador: vitória da casa, vitória de fora ou empate.
data Resultado = VenceCasa | VenceFora | Empate
  deriving (Eq, Show)

-- Resultado de jogos com marcador: golos da casa e golos de fora.
data Golos = Golos Int Int
  deriving (Eq, Show)

-- Uma partida serve para qualquer tipo de resultado r.
data Partida r = Partida
  { casa :: Participante
  , fora :: Participante
  , resultado :: Maybe r
  } deriving (Eq, Show)

data Classificacao = Classificacao
  { participante :: Participante
  , pontos :: Int
  , jogos :: Int
  , vitorias :: Int
  , empates :: Int
  , derrotas :: Int
  , diferenca :: Int
  } deriving (Eq, Show)

-- O que é específico de cada jogo.
--   pontuar:   pontos da casa e de fora que um resultado dá
--   saldo:     diferença do ponto de vista da casa, positiva se ganhou e negativa se perdeu
--   desempate: ordem entre duas linhas da classificação
--   validar:   recusa resultados inválidos do jogo
data Regras r = Regras
  { pontuar :: r -> (Int, Int)
  , saldo :: r -> Int
  , desempate :: Classificacao -> Classificacao -> Ordering
  , validar :: r -> Either Erro r
  }

data Formato = Liga | Eliminatorias
  deriving (Eq, Show)

data Erro
  = ParticipanteInexistente Int
  | MesmoParticipante Int
  | PartidaInexistente Int Int
  | PartidaJaJogada Int Int
  | IdRepetido Int
  | NumeroInvalido Formato Int
  | GolosNegativos Int Int
  | EmpateEmEliminatoria Int Int
  deriving (Eq, Show)

-- Árvore de eliminatórias: cada jogo junta o vencedor de duas sub-árvores.
data Bracket
  = Folha Participante
  | Jogo Bracket Bracket
  deriving (Eq, Show)

data Torneio r = Torneio
  { participantes :: [Participante]
  , partidas :: [Partida r]
  , formato :: Formato
  , regras :: Regras r
  }
