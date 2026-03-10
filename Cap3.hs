-- Exercício 3.3

data Jogada = Pedra | Papel | Tesoura deriving (Show)

data Resultado = VitoriaJ1 | VitoriaJ2 | Empate deriving (Show)

partida :: Jogada -> Jogada -> Resultado
partida Pedra  Tesoura = VitoriaJ1
partida Papel  Pedra   = VitoriaJ1
partida Tesoura Papel  = VitoriaJ1
partida Tesoura Pedra  = VitoriaJ2
partida Pedra  Papel   = VitoriaJ2
partida Papel  Tesoura = VitoriaJ2
partida _      _       = Empate



-- Exercício 3.7

palindromo :: String -> Bool
palindromo s = s == reverse s



-- Exercício 3.10

revNum :: Int -> String -> String
revNum n s = reverse (take n s) ++ drop n s



-- Exercício 3.13

data Metros = Metros Int Double | MetragemInvalida deriving (Show)

areaQuadrado :: Metros -> Metros
areaQuadrado (Metros 1 v) = Metros 2 (v * v)
areaQuadrado _            = MetragemInvalida

areaRet :: Metros -> Metros -> Metros
areaRet (Metros 1 a) (Metros 1 b) = Metros 2 (a * b)
areaRet _ _                       = MetragemInvalida

areaCubo :: Metros -> Metros
areaCubo (Metros 1 v) = Metros 2 (6 * v * v)
areaCubo _            = MetragemInvalida



-- Exercício 3.16

data Numero = Ok Double | Erro deriving (Show)

dividir :: Numero -> Numero -> Numero
dividir (Ok a) (Ok b)
  | b == 0    = Erro
  | otherwise = Ok (a / b)
dividir _ _ = Erro



-- Exercício 3.17

data Cripto = Mensagem String | Cifrado String | ErroCripto deriving (Show)

encriptar :: Cripto -> Cripto
encriptar (Mensagem s) = Cifrado [succ c | c <- s]
encriptar _            = ErroCripto

decriptar :: Cripto -> Cripto
decriptar (Cifrado s) = Mensagem [pred c | c <- s]
decriptar _           = ErroCripto