module Library where
import PdePreludat
import GHC.Generics (D)
import Data.Semigroup (diff)

doble :: Number -> Number
doble x = x * 2
-------------------------------------------------------------
type TiempoPenalizado = Number
type Modelo = String
type Marca = String
-- Estructura Autos
type Ruedas = Number
type Chasis = Number
data Auto = NuevoAuto {
    apodos :: [String],
    marca :: Marca,
    modelo :: Modelo,
    desgasteChasis :: Number,
    desgasteRuedas :: Number,
    velocidadMaxima :: Number,
    tiempoDeCarrera :: Number
}deriving (Show, Eq, Ord)


-- 1) Modelar el Auto
autoFerrari :: Auto
autoFerrari = NuevoAuto {apodos= ["La nave", "El fierro", "Ferrucho"], marca = "Ferrari", modelo = "F50", desgasteRuedas = 0, desgasteChasis = 0, velocidadMaxima = 65, tiempoDeCarrera = 0}
autoLamborghini :: Auto
autoLamborghini = NuevoAuto {apodos= ["Lambo", "La bestia"], marca = "Lamborghini", modelo = "Diablo", desgasteRuedas = 4,desgasteChasis = 7, velocidadMaxima = 73, tiempoDeCarrera = 0}
autoFiat :: Auto
autoFiat = NuevoAuto {apodos= ["La bolita", "Fitito"], marca = "Fiat", modelo = "600", desgasteRuedas = 27, desgasteChasis = 33, velocidadMaxima = 44, tiempoDeCarrera = 0}
autoPeugeot :: Auto
autoPeugeot = NuevoAuto {apodos= ["El rey del desierto"], marca = "Peugeot", modelo = "504", desgasteRuedas = 0, desgasteChasis = 0, velocidadMaxima = 40, tiempoDeCarrera = 0}


-- 2) Estado de salud del auto
estaEnBuenEstado :: Auto -> Bool
estaEnBuenEstado auto = not (esPeugeot auto) && ((tiempoDeCarrera auto < 100) && (desgasteChasis auto< 20) )|| ((tiempoDeCarrera auto > 100) && (desgasteChasis auto< 40) && (desgasteRuedas auto< 60) )

esPeugeot :: Auto -> Bool
esPeugeot auto = marca auto == "Peugeot"


noDaMas :: Auto -> Bool
noDaMas auto = ((take 2 (head (apodos auto)) == "La") && desgasteChasis auto> 80) || desgasteRuedas auto> 80


esUnChiche :: Auto -> Bool
esUnChiche auto
    | desgasteChasis auto < 20 && even (length (apodos auto)) = True
    | desgasteChasis auto < 50 && odd (length (apodos auto)) = True
    | otherwise = False


esUnaJoya :: Auto -> Bool
esUnaJoya auto = desgasteRuedas auto == 0 && desgasteChasis auto == 0 && length (apodos auto) == 1


nivelDeChetez :: Auto -> Number
nivelDeChetez auto = 20 * length (apodos auto) * length (modelo auto)

supercalifragilisticaespialidosa :: Auto -> Number
supercalifragilisticaespialidosa auto = length (head (apodos auto))

riesgoDelAuto :: Auto -> Number
riesgoDelAuto auto
    | estaEnBuenEstado auto = riesgoBase auto
    | otherwise = riesgoBase auto * 2

riesgoBase :: Auto -> Number
riesgoBase auto = velocidadMaxima auto * 0.1 * desgasteRuedas auto


-- 3) Manos a la obra
repararAuto :: Auto -> Auto
repararAuto auto = auto {desgasteRuedas = 0, desgasteChasis = desgasteChasis auto* 0.15}

penalidadDeTiempo :: Auto -> TiempoPenalizado -> Auto
penalidadDeTiempo auto tiempoPenalizado = auto {tiempoDeCarrera = tiempoDeCarrera auto + tiempoPenalizado}

ponerNitro :: Auto -> Auto
ponerNitro auto = auto {velocidadMaxima = velocidadMaxima auto * 1.2}

bautizarAuto :: Auto -> String -> Auto
bautizarAuto auto nuevoApodo = auto {apodos = apodos auto ++ [nuevoApodo]}

desarmadero :: Marca -> Modelo -> Auto -> Auto
desarmadero nuevaMarca nuevoModelo auto = auto {apodos = ["Nunca taxi"], marca = nuevaMarca, modelo = nuevoModelo}
-------------------------------------------------------------
type Angulo = Number
type Longitud = Number
type CambiosDeDireccion = Number
type DiametroRulo = Number
type Curva = (Angulo, Longitud)
-- Estructura tramos
data TramosDeLaPista = NuevosTramosDeLasPistas {
    curvas :: [Curva],
    rectas :: [Longitud],
    zigZag :: [CambiosDeDireccion],
    rulos :: [DiametroRulo]
    -- No se usan por el momento los boxes
}


-- Funciones utilizadas luego en los calculos de los desgastes y Modelos
-- Curvas
curvaPeligrosa :: (Angulo, Longitud)
curvaPeligrosa = (60, 300)

curvaTranca :: (Angulo, Longitud)
curvaTranca = (110, 550)

-- Rectas
tramoRectoClassic :: Longitud
tramoRectoClassic = 715

tramito :: Longitud
tramito = 260

-- ZigZag
zigZagLoco :: CambiosDeDireccion
zigZagLoco = 5

casiCurva :: CambiosDeDireccion
casiCurva = 1

-- Rulo en el Aire

ruloClasico :: DiametroRulo
ruloClasico = 13

deseoDeMuerte :: DiametroRulo
deseoDeMuerte = 26


-- 5)
calcularNivelDeJoyez :: Auto -> Number
calcularNivelDeJoyez auto
    | tiempoDeCarrera auto <= 50 = 1
    | not (esUnaJoya auto) = 0
    | otherwise = 2

nivelDeJoyez :: [Auto] -> Number
nivelDeJoyez listaAutos = sum (map calcularNivelDeJoyez listaAutos)

tiempoDeCarreraMayorADoscientos :: Auto -> Bool
tiempoDeCarreraMayorADoscientos auto = tiempoDeCarrera auto <= 200

paraEntendidos :: [Auto] -> Bool
paraEntendidos listaAutos = all estaEnBuenEstado listaAutos && all tiempoDeCarreraMayorADoscientos listaAutos


--transitar tramos

transitarCurva :: Curva -> Auto -> Auto
transitarCurva curva auto = auto{desgasteRuedas = desgasteRuedas auto + 3 *  snd curva / fst curva , tiempoDeCarrera = tiempoDeCarrera auto + snd curva / (velocidadMaxima auto / 2)}

transitarTramoRecto :: Longitud -> Auto -> Auto
transitarTramoRecto longitudTramoRecto auto = auto{desgasteChasis = desgasteChasis auto + 0.01 * longitudTramoRecto, tiempoDeCarrera = tiempoDeCarrera auto + longitudTramoRecto / velocidadMaxima auto}


transitarZigZag :: CambiosDeDireccion -> Auto -> Auto
transitarZigZag cantidadDeCambiosDeDireccion auto = auto{tiempoDeCarrera = tiempoDeCarrera auto + cantidadDeCambiosDeDireccion * 3, desgasteChasis = 5 + desgasteChasis auto, desgasteRuedas = desgasteRuedas auto + velocidadMaxima auto * cantidadDeCambiosDeDireccion / 10}

transitarRuloEnElAire :: DiametroRulo -> Auto -> Auto
transitarRuloEnElAire diametroRulo auto = auto{desgasteRuedas = desgasteRuedas auto + diametroRulo * 1.5, tiempoDeCarrera = tiempoDeCarrera auto + 5 * diametroRulo / velocidadMaxima auto}


-------------------------------------------------------------------------------
--------------------------------Entregas 2-------------------------------------
-------------------------------------------------------------------------------

--1 A)

-- modelado de equipos

data Equipo = NuevoEquipo {
    nombre :: String,
    autos :: [Auto],
    presupuesto :: Number
} deriving (Show, Eq, Ord)

-- modelo un equipo para hacer tests

alpine :: Equipo
alpine = NuevoEquipo{nombre = "Alpine", autos = [], presupuesto = 0}



agregarAutoAEquipo :: Equipo -> Auto -> Equipo
agregarAutoAEquipo equipo auto
    |presupuesto equipo >= 1000 * velocidadMaxima auto = equipo {autos = auto : autos equipo, presupuesto = presupuesto equipo - 1000 * velocidadMaxima auto}
    |otherwise = equipo





hacer :: (Auto -> Auto) -> (Auto -> Number) -> Equipo -> Equipo
hacer queHacer valorDeHacer equipo
  | null(autos equipo) || presupuesto equipo < valorDeHacer (head (autos equipo)) = equipo
  | otherwise =  equipo{ autos = queHacer (head (autos equipo)) : autos hacerElResto, presupuesto = presupuesto hacerElResto}

    where
      hacerElResto = hacer queHacer valorDeHacer equipo{presupuesto = presupuesto equipo - valorDeHacer (head (autos equipo)), autos = tail (autos equipo)}


ferrarizarHacer :: Auto -> Auto
ferrarizarHacer auto 
  |esFerrari auto = auto 
  |otherwise = desarmadero "Ferrari" "F50" auto

ferrarizarValor :: Auto -> Number
ferrarizarValor auto 
  | esFerrari auto = 0
  | otherwise = 3500
  
esFerrari :: Auto -> Bool
esFerrari = (=="Ferrari") . marca

repararValor :: Auto -> Number
repararValor auto = (desgasteChasis auto - desgasteChasis (repararAuto auto)) * 500


optimizarValor :: Auto -> Number
optimizarValor = (100*) . velocidadMaxima 




--1 B
repararEquipo :: Equipo -> Equipo
repararEquipo = hacer repararAuto repararValor

--1 C
optimizarEquipo :: Equipo -> Equipo
optimizarEquipo = hacer  ponerNitro optimizarValor

--1 D
ferrarizarEquipo :: Equipo -> Equipo
ferrarizarEquipo = hacer ferrarizarHacer ferrarizarValor








--2 

costoDeReparacionDeEquipo :: Equipo -> Number
costoDeReparacionDeEquipo = sum . map costoDeReparacionDeUnAuto . autos

costoDeReparacionDeUnAuto ::  Auto -> Number
costoDeReparacionDeUnAuto auto = (desgasteChasis auto - desgasteChasis (repararAuto auto)) * 500


--3    

infinia :: Equipo
infinia = NuevoEquipo{autos = generadorAutosInfinia 1, presupuesto = 5000, nombre = "Infinia"}

generadorAutosInfinia :: Number -> [Auto]
generadorAutosInfinia n = autoFerrari{desgasteChasis = 1, velocidadMaxima = n * velocidadMaxima autoFerrari} : generadorAutosInfinia (n+1)

{-Contestar qué sucede si:

Se realiza una reparación en equipo de ese equipo:

  Si se realiza una reparacion de equipo a infinia, lo que pasara es que se reparan los primeros 11 Ferraris. Los otros no se podran modificar ya que el presupuesto quedará en $325. 

Se optimizan los autos de ese equipo:

  Si se optimiza el equipo infinia, dara como resultado el mismo equipo ya que no alcanza el dinero para optimizar ni siquiera el primer auto ya que el coste sera de $6500 (65 (vel max) * 100) .

Se ferrarizan sus autos:

  Si se desea ferrarizar los autos de infinia, solamente se podra ferrarizar el primero ya que el costo de ferrarizar es de $3500, y el presupuesto del equipo es de $5000.

Se quiere conocer el costo total de reparación del equipo:

  El coste total de reparacion de equipo sera de 0 por ser todos ferraris.

-}

--4 A)

tramoConBoxes :: (Auto -> Auto) -> Auto -> Auto
tramoConBoxes transitarTramo  = transitarTramo . irABoxes

irABoxes :: Auto -> Auto
irABoxes auto
  | not (estaEnBuenEstado auto) = repararAuto auto{tiempoDeCarrera = tiempoDeCarrera auto + 10}
  | otherwise = auto

--4 B)

tramoMojado ::  (Auto -> Auto) -> Auto -> Auto
tramoMojado transitarTramo auto = (transitarTramo auto){tiempoDeCarrera =  tiempoDeCarrera auto + 1.5 * (tiempoDeCarrera (transitarTramo auto) - tiempoDeCarrera auto)}

--4 C)

calculoAuxRipio :: Auto -> (Auto -> Auto) -> (Auto -> Number) -> Number
calculoAuxRipio auto  tramo caracteristica = 2 * (caracteristica (tramo auto) - caracteristica auto)

tramoConRipio ::  (Auto -> Auto) -> Auto  -> Auto
tramoConRipio transitarTramo auto = auto{tiempoDeCarrera = tiempoDeCarrera auto + calculoAuxRipio auto transitarTramo tiempoDeCarrera, desgasteChasis = desgasteChasis auto + calculoAuxRipio auto transitarTramo desgasteChasis , desgasteRuedas = desgasteRuedas auto + calculoAuxRipio auto transitarTramo desgasteRuedas}

--4 D)

tramoConObstruccion :: Number -> (Auto -> Auto) -> Auto -> Auto
tramoConObstruccion metrosObstruccion tramoATransitar auto = tramoATransitar auto{desgasteRuedas = 2 * metrosObstruccion + desgasteRuedas auto}

--4 E)

tramoConTurbo :: (Auto -> Auto) -> Auto -> Auto
tramoConTurbo tramoATransitar auto = volverASuVelocidad (transitarConTurbo tramoATransitar auto)

transitarConTurbo :: (Auto -> Auto)-> Auto ->Auto
transitarConTurbo tramoATransitar auto = tramoATransitar auto{velocidadMaxima = velocidadMaxima auto * 2}

volverASuVelocidad :: Auto ->Auto
volverASuVelocidad auto = auto{velocidadMaxima = velocidadMaxima auto / 2}

--5

pasarPorTramo :: (Auto -> Auto) -> Auto -> Auto
pasarPorTramo tramoATransitar auto
  |noDaMas auto = auto
  |otherwise = tramoATransitar auto

--6 

type Tramo = Auto -> Auto

data Pista = NuevaPista {
  nombrePista :: String,
  paisPista :: String,
  precio :: Number,
  tramosPista :: [Tramo]
}

--A)

vueltaALaManzana :: Pista
vueltaALaManzana = NuevaPista{nombrePista = "La manzana", paisPista = "Italia", precio = 30,
                  tramosPista = map pasarPorTramo [transitarTramoRecto 130, transitarCurva (90,13), transitarTramoRecto 130, transitarCurva (90,13),transitarTramoRecto 130, transitarCurva (90,13),transitarTramoRecto 130, transitarCurva (90,13)]}

--B)

superPista :: Pista
superPista = NuevaPista{nombrePista = "superPista", paisPista = "Argentina", precio = 300,
            tramosPista = map pasarPorTramo [transitarTramoRecto tramoRectoClassic, transitarCurva curvaTranca,tramoConTurbo (transitarTramoRecto tramito), tramoMojado (transitarTramoRecto tramito), transitarRuloEnElAire 10, tramoConObstruccion 2 (transitarCurva (80,400)), transitarCurva (115, 650), transitarTramoRecto 970, transitarCurva curvaPeligrosa, tramoConRipio (transitarTramoRecto tramito), tramoConBoxes (transitarTramoRecto 800), tramoConObstruccion 5 (transitarZigZag casiCurva), transitarZigZag 2, tramoMojado (tramoConRipio (transitarRuloEnElAire deseoDeMuerte)), transitarRuloEnElAire ruloClasico, transitarZigZag zigZagLoco]}

--C)

pegaUnAutoLaVuelta :: [Tramo] -> Auto -> Auto
pegaUnAutoLaVuelta [] auto = auto
pegaUnAutoLaVuelta (tramo:tramos) auto = pegaUnAutoLaVuelta tramos (tramo auto)

peganLaVuelta :: [Tramo] -> [Auto] -> [Auto]
peganLaVuelta tramos autos = map (pegaUnAutoLaVuelta tramos) autos

peganLaVueltaConEliminacion :: [Tramo] -> [Auto] -> [Auto]
peganLaVueltaConEliminacion tramos autos = filter (not . noDaMas) (map (pegaUnAutoLaVuelta tramos) autos)

--7 A)

data Carrera = NuevaCarrera{
  pista :: Pista,
  vueltas :: Number
}

--7 B)

tourBuenosAires :: Carrera
tourBuenosAires = NuevaCarrera{pista = superPista, vueltas = 20}


--7 C)

type Vuelta = [Auto]

data DatosCarrera = NuevosDatos{
  datosVueltas :: [Vuelta],
  ganador :: Auto,
  tiempoDelSegundo :: Number,
  tiempoTras2VueltasDelPrimero :: Number,
  cantAutosQueFinalizaron :: Number
} deriving (Show, Eq, Ord)

jugarCarrera :: Carrera -> [Auto] -> [Vuelta]
jugarCarrera carrera autos
  | vueltas carrera == 1 = [subFuncionJugar carrera autos]
  | otherwise = subFuncionJugar carrera autos : jugarCarrera (carrera{vueltas = -1 + vueltas carrera})  (subFuncionJugar carrera autos)

subFuncionJugar :: Carrera -> [Auto] -> [Auto]
subFuncionJugar carrera autos = ordenarPorTiempo (peganLaVueltaConEliminacion (tramosPista (pista carrera)) autos)

muestraCarrera :: Carrera -> [Auto] -> DatosCarrera
muestraCarrera carrera autos = NuevosDatos{datosVueltas = carreraJugada, 
                                          ganador = head (last carreraJugada), 
                                          tiempoDelSegundo =  tiempoDeCarrera (last carreraJugada !! 1), 
                                          tiempoTras2VueltasDelPrimero = tiempoDeCarrera (head carreraJugada !! 1), 
                                          cantAutosQueFinalizaron = length (last carreraJugada)}

  where
    carreraJugada = jugarCarrera carrera autos


ordenarPorTiempo :: [Auto] -> [Auto]
ordenarPorTiempo [] = []
ordenarPorTiempo (primero:elResto) = insertarOrdenado primero (ordenarPorTiempo elResto)

insertarOrdenado :: Auto -> [Auto] -> [Auto]
insertarOrdenado auto [] = [auto]
insertarOrdenado auto (segundo:elResto)
  | tiempoDeCarrera auto <= tiempoDeCarrera segundo = auto : segundo : elResto
  | otherwise = segundo : insertarOrdenado auto elResto

--7 D)  Usamos esta pista para los test (jugarCarrera)

parqueChacabuco :: Pista
parqueChacabuco = NuevaPista{nombrePista = "Chacabuco", paisPista = "CABA", precio = 30, tramosPista = map pasarPorTramo [transitarTramoRecto 10, transitarCurva (5,10), transitarZigZag 2, transitarRuloEnElAire 1]}

cabaGP :: Carrera
cabaGP = NuevaCarrera{pista = parqueChacabuco, vueltas = 5}
