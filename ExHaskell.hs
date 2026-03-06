module ExHaskell where

 {-
 3.7) Faça uma função que receba uma String e retorne
 True se esta for um palíndromo; caso contrário, False.
 -}

palindromo :: String -> Bool
palindromo palavra = palavra == reverse palavra

{-
 3.3) Implemente uma função que simule o vencedor
 de uma partida de pedra, papel e tesoura usando tipos criados.
 Casos de empate devem ser considerados em seu tipo.
 -}

data Jogada = Pedra | Papel | Tesoura deriving (Show)

data Resultado = Jogador1 | Jogador2 | Empate deriving (Show)

jokenpo :: Jogada -> Jogada -> Resultado
jokenpo Pedra Tesoura = Jogador1
jokenpo Pedra Papel = Jogador2
jokenpo Papel Pedra = Jogador1
jokenpo Papel Tesoura = Jogador2
jokenpo Tesoura Papel = Jogador1
jokenpo Tesoura Pedra = Jogador2
jokenpo _ _ = Empate

{-
3.9) Faça uma função que recebe três Strings x , y e z como
parâmetro. A função retorna uma tupla com três coordenadas
contendo a ordem reversa em cada. A primeira coordenada deve
conter string reversa do primeiro parâmetro, e assim por diante.
-}

reverter :: String -> String -> String -> (String, String, String)
reverter x y z = (reverse x, reverse y, reverse z)

{-
3.5) Sabe-se que as unidades imperiais de comprimento podem
ser Inch , Yard ou Foot (há outras ignoradas aqui). Sabe-se
que 1in=0.0254m , 1yd=0.9144m , 1ft=0.3048 . Faça a função
converterMetros que recebe a unidade imperial e o valor
correspondente nesta unidade. Esta função deve retornar o valor
em metros.
 -}

data Unidade = Inch | Yard | Foot deriving (Show)

converterMetros :: Unidade -> Double -> Double
converterMetros Inch x = x * 0.0254
converterMetros Yard x = x * 0.9144
converterMetros Foot x = x * 0.3048

{-
3.11) Crie o tipo de dado Binario que pode ser Zero ou
Um . Faça outro tipo de dado chamado Funcao que pode ser
Soma2 , Maior , Menor ou Mult2 . Implemente a função
aplicar que recebe uma Funcao e dois Binarios . Seu retorno
consiste em executar a operação desejada. Exemplo:
aplicar Soma2 Um Um = Zero
-}

data Binario = Zero | Um deriving (Show)

data Funcao = Soma2 | Maior | Menor | Mult2 deriving (Show)

aplicar :: Funcao -> Binario -> Binario -> Binario

aplicar Soma2 Zero Zero = Zero
aplicar Soma2 Zero Um = Um
aplicar Soma2 Um Zero = Um
aplicar Soma2 Um Um = Zero

aplicar Mult2 Zero _ = Zero
aplicar Mult2 _ Zero = Zero
aplicar Mult2 Um Um = Um

aplicar Maior Zero Zero = Zero
aplicar Maior Zero Um = Um
aplicar Maior Um Zero = Um
aplicar Maior Um Um = Um

aplicar Menor Zero Zero = Zero
aplicar Menor Zero Um = Zero
aplicar Menor Um Zero = Zero
aplicar Menor Um Um = Um