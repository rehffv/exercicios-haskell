{-
Escolha 5 exercícios dentre os 21 do capítulo 3, e marque o professor no GitHub (@romefeller):


3.3) Implemente uma função que simule o vencedor de uma
partida de pedra, papel e tesoura usando tipos criados. Casos de
empate devem ser considerados em seu tipo.
-}

data Jogada = Pedra | Papel | Tesoura
    deriving (Show, Eq)

data Resultado = VITORIA_JOGADOR_1 | VITORIA_JOGADOR_2 | Empate
    deriving Show


partida :: Jogada -> Jogada -> Resultado
partida x y =
    case x == y of
        True -> Empate
        False ->
            case (x,y) of
                (Pedra, Tesoura) -> VITORIA_JOGADOR_1
                (Papel, Pedra)   -> VITORIA_JOGADOR_1
                (Tesoura, Papel) -> VITORIA_JOGADOR_1
                _ -> VITORIA_JOGADOR_2


{-
3.6) Faça um novo tipo chamado Mes , que possui como
valores todos os meses do ano. Implemente:
A função checaFim , que retorna o número de dias
que cada mês possui (considere fevereiro tendo 28
dias).
A função prox , que recebe um mês atual e retorna o
próximo mês.
A função estacao , que retorna a estação do ano de
acordo com o mês e com o hemisfério.
Use apenas tipos criados pela palavra data aqui.
-}

data Mes = Janeiro | Fevereiro | Março | Abril | Maio | Junho 
        | Julho | Agosto | Setembro | Outubro | Novembro | Dezembro
        deriving Show

checaFim :: Mes -> Int

checaFim Fevereiro = 28
checaFim Abril     = 30
checaFim Junho     = 30
checaFim Setembro  = 30
checaFim Novembro  = 30
checaFim _         = 31

prox :: Mes -> Mes
prox Janeiro   = Fevereiro
prox Fevereiro = Março
prox Março     = Abril
prox Abril     = Maio
prox Maio      = Junho
prox Junho     = Julho
prox Julho     = Agosto
prox Agosto    = Setembro
prox Setembro  = Outubro
prox Outubro   = Novembro
prox Novembro  = Dezembro
prox Dezembro  = Janeiro


data Hemisferio = Norte | Sul
  deriving Show

data Estacao = Verao | Outono | Inverno | Primavera
  deriving Show

estacao :: Mes -> Hemisferio -> Estacao

-- Hemisfério Sul
estacao Dezembro Sul  = Verao
estacao Janeiro Sul   = Verao
estacao Fevereiro Sul = Verao

estacao Março Sul = Outono
estacao Abril Sul = Outono
estacao Maio Sul  = Outono

estacao Junho Sul  = Inverno
estacao Julho Sul  = Inverno
estacao Agosto Sul = Inverno

estacao _ Sul = Primavera

-- Hemisfério Norte
estacao Dezembro Norte  = Inverno
estacao Janeiro Norte   = Inverno
estacao Fevereiro Norte = Inverno

estacao Março Norte = Primavera
estacao Abril Norte = Primavera
estacao Maio Norte  = Primavera

estacao Junho Norte  = Verao
estacao Julho Norte  = Verao
estacao Agosto Norte = Verao

estacao _ Norte = Outono



{-
3.7) Faça uma função que receba uma String e retorne
True se esta for um palíndromo; caso contrário, False .
-}

ehPalindromo :: String -> Bool
ehPalindromo x = reverse x == x

{-
3.10) Faça uma função chamada revNum , que receba uma
String s e um Int n . Esta deverá retornar as n primeiras letras
em ordem reversa e o restante em sua ordem normal. Exemplo:
revNum 4 "FATEC" = "ETAFC"
-}

revNum :: String -> Int -> String
revNum s n = reverse (take n s) ++ drop n s

{-
3.11) Crie o tipo de dado Binario que pode ser Zero ou
Um . Faça outro tipo de dado chamado Funcao que pode ser
Soma2 , Maior , Menor ou Mult2 . Implemente a função
aplicar que recebe uma Funcao e dois Binarios . Seu retorno
consiste em executar a operação desejada. Exemplo:
aplicar Soma2 Um Um = Zero
-}

data Binario = Zero | Um
    deriving Show

data Funcao  = Soma2 | Maior | Menor | Mult2
    deriving Show

aplicar :: Funcao -> Binario -> Binario -> Binario

-- Soma
aplicar Soma2 Zero Zero = Zero
aplicar Soma2 Zero Um   = Um
aplicar Soma2 Um Zero   = Um
aplicar Soma2 Um Um     = Zero

-- Maior
aplicar Maior Zero Zero = Zero
aplicar Maior Zero Um   = Um
aplicar Maior Um Zero   = Um
aplicar Maior Um Um     = Um

-- Menor
aplicar Menor Zero Zero = Zero
aplicar Menor Zero Um   = Zero
aplicar Menor Um Zero   = Zero
aplicar Menor Um Um     = Um

-- Multiplicação
aplicar Mult2 Zero _ = Zero
aplicar Mult2 _ Zero = Zero
aplicar Mult2 Um Um  = Um