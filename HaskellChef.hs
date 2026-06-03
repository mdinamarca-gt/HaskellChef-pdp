module Parcial where
import Text.Show.Functions()

doble :: Int -> Int
doble = (*2)


type Ingrediente = String 
type Gramos = Number 
type Componente = (Ingrediente, Gramos)

data Participante = unParticipante {
    nombre :: String,
    trucos :: [Plato -> Plato],
    especialidad :: Plato
}

data Plato = unPlato {
    dificultad :: Number,
    componentes :: [Componente]
}

enduzar ::  Number -> Plato -> Plato 
endulzar unosGramos unPlato = unPlato { 
    componentes = componentes unPlato ++ [("Azucar", unosGramos)]
}
 
 salar :: Number -> Plato -> Plato
 salar unosGramos unPlato = unPlato{
    componentes = componentes unPlato ++ [("Sal", unosGramos)]
 }

 darSabor :: Number -> Number -> Plato -> Plato 
 darSabor grAzucar grSal = salar grSal . endulzar grAzucar
 

duplicarIngrediente :: Componente -> (String, Number) 
duplicarIngrediente (ingrediente, gramos) = (ingrediente, gramos * 2) 

 duplicarPorcion :: Plato -> Plato 
 duplicarPorcion unPlato = unPlato {
    componentes = map duplicarIngrediente (componentes unPlato)
 }

simplificar :: Plato -> Plato
simplificar unPlato 
    | esComplejo unPlato = unPlato {
        dificultad = 5 
        componentes = filter ((>=10) . snd) (componentes unPlato)
    | otherwise = unPlato 
}

tieneIngrediente :: String -> Plato -> Bool
tieneIngrediente unIngrediente unPlato = any ((== unIngrediente) . fst) (componentes unPlato)

esComplejo :: Plato -> Bool 
esComplejo unPlato = length (componentes unPlato) > 5 && dificultad unPlato > 7 

esVegano :: Plato -> Bool
esVegano unPlato = not (tieneIngrediente "Carne" unPlato) && not (tieneIngrediente "Huevo" unPlato) && not (tieneIngrediente "Leche" unPlato) 

esSinTacc :: Plato -> Bool
esSinTacc unPlato = not (tieneIngrediente "Harina" unPlato)

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = cantidadDeSal unPlato > 2

cantidadDeSal :: Plato -> Gramos
cantidadDeSal = sum . map snd . filter ((== "Sal") . fst) . componentes

platoDePepe :: Plato
platoDePepe = unPlato {
    dificultad = 8,
    componentes = 
        [("Sal", 3)
        , (_,_)
        , (_,_)
        , (_,_)
        , (_,_)
        , (_,_)
        ]
}

pepeRonccino :: Participante 
pepeRonccino = unParticipante {
    nombre = "Pepe Ronccino",
    trucos = 
        [ darSabor 2 5 
        , simplificar
        , duplicarPorcion
        ], 
    especialidad = platoDePepe
}

aplicarTrucos :: [Plato -> Plato] -> Plato -> Plato
aplicarTrucos unosTrucos unPlato = 
    foldl (flip ($)) unPlato unosTrucos

cocinar :: Participante -> Plato 
cocinar unParticipante = 
    aplicarTrucos (trucos unParticipante) (especialidad unParticipante ) 

pesoTotal :: Plato -> Gramos 
pesoTotal unPlato = sum (map snd (componentes unPlato))

esMejorQue :: Plato -> Plato -> Bool 
esMejorQue unPlato otroPlato = 
    dificultad unPlato > dificultad otroPlato && 
    pesoTotal unPlato < pesoTotal otroPlato

participanteEstrella :: [Participante] -> Participante 
participanteEstrella = 
    foldl1 mejorParticipante 

mejorParticipante :: Participante -> Participante -> Participante 
mejorParticipante unParticipante otroParticipante 
    | esMejorQue (cocinar unParticipante) (cocinar otroParticipante) = unParticipante
    | otherwise = otroParticipante

