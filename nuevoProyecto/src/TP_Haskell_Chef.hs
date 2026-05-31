module Library where

import PdePreludat

-- Parte A del TP

data Participante = Participante {
    nombre :: String,
    platoEspecial :: Plato,
    trucosCocina :: [Plato -> Plato]
} deriving (Show)

data Plato = Plato {
    nombre :: String,
    dificultad :: Number,
    componentes :: [Componente]
} deriving (Show, Eq) 

data Componente = Componente {
    gramos :: Number,
    ingrediente :: String
} deriving (Show, Eq)

endulzar :: Componente -> Plato -> Plato
endulzar unComponente unPlato = unPlato { componentes = unComponente : componentes unPlato }

salar :: Componente -> Plato -> Plato
salar unComponente unPlato = unPlato { componentes = unComponente : componentes unPlato, nombre = nombre unPlato ++ " flama" }

darSabor :: Componente -> Componente -> Plato -> Plato
darSabor unComponente otroComponente unPlato = (salar unComponente . endulzar otroComponente) unPlato

duplicarPorcion :: Plato -> Plato
duplicarPorcion unPlato = unPlato { componentes = (map duplicarComponente . componentes) unPlato }
    where duplicarComponente unComponente = unComponente { gramos = gramos unComponente * 2 }

simplificar :: Plato -> Plato
simplificar unPlato
    | dificultad unPlato > 7 && length (componentes unPlato) > 5 = unPlato { dificultad = 5 , componentes = filter (\componente -> gramos componente >= 10) (componentes unPlato) } 
    | otherwise = unPlato

esVegano :: Plato -> Bool
esVegano unPlato = not (any esIngredienteAnimal (map ingrediente (componentes unPlato)))
    where esIngredienteAnimal ingrediente = ingrediente `elem` ["carne", "pollo", "pescado", "huevo", "lacteo"] 

esSinTacc :: Plato -> Bool
esSinTacc unPlato = not ("harina" `elem` (map ingrediente (componentes unPlato)))

esComplejo :: Plato -> Bool
esComplejo unPlato = dificultad (unPlato) > 7 && length (componentes unPlato) > 5

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = sum(map gramos (filter (\componente -> ingrediente componente == "sal") (componentes unPlato))) > 2

-- Parte B del TP

pepeRonccino :: Participante
pepeRonccino = Participante {
    nombre = "Pepe Ronccino",
    platoEspecial = Plato {
        nombre = "Pasta al pesto",
        dificultad = 8,
        componentes = [Componente { gramos = 200, ingrediente = "pasta" }, 
        Componente { gramos = 50, ingrediente = "pesto" }, 
        Componente { gramos = 10, ingrediente = "sal" }, 
        Componente { gramos = 20, ingrediente = "queso" },
        Componente { gramos = 5, ingrediente = "ajo" },
        Componente { gramos = 5, ingrediente = "aceite" }] 
    } ,
    trucosCocina = [darSabor (Componente { gramos = 2, ingrediente = "sal" }) (Componente { gramos = 5, ingrediente = "azucar" }), simplificar, duplicarPorcion] 
}

-- Parte C del TP

cocinar :: Participante -> Plato
cocinar unParticipante = foldl (\platoActual truco -> truco platoActual) (platoEspecial unParticipante) (trucosCocina unParticipante)

esMejorQue :: Plato -> Plato -> Bool
esMejorQue unPlato otroPlato = dificultad unPlato > dificultad otroPlato && sum(map gramos (componentes unPlato)) < sum(map gramos (componentes otroPlato))

participanteEstrella :: [Participante] -> Participante
participanteEstrella participantes = foldl1 enfrentar participantes
    where enfrentar participante1 participante2 
            | cocinar participante1 `esMejorQue` cocinar participante2 = participante1
            | otherwise = participante2

-- Punto C participante Estrella pero con recursividad, dejo las dos opciones para entender las dos formas de hacerlo.

--participanteEstrella :: [Participante] -> Participante
--participanteEstrella [unParticipante] = unParticipante
--participanteEstrella (unParticipante:restoParticipantes) 
--    | cocinar unParticipante `esMejorQue` cocinar mejorDelResto = unParticipante
--    | otherwise = mejorDelResto
--    where mejorDelResto = participanteEstrella restoParticipantes