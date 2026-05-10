module Spec where
import PdePreludat
import Library
import Test.Hspec


correrTests :: IO ()
correrTests = hspec $ do

  describe "Test de ejemplo" $ do
    it "El pdepreludat se instaló correctamente" $ do
      doble 1 `shouldBe` 2

  describe "La función estaEnBuenEstado funciona correctamente" $ do
    it "Un auto Peugeot no está en buen estado" $ do
      estaEnBuenEstado autoPeugeot `shouldBe` False

    it "Un auto marca Lamborghini, con tiempo en pista de 99 segundos y desgaste de chasis 7 está en buen estado" $ do
      estaEnBuenEstado autoLamborghini {tiempoDeCarrera = 99, desgasteRuedas = 0, desgasteChasis = 7} `shouldBe` True

    it "Un auto marca Fiat, con tiempo en pista de 99 segundos y desgaste de chasis 33 no está en buen estado" $ do
      estaEnBuenEstado autoFiat {tiempoDeCarrera = 99, desgasteRuedas = 0, desgasteChasis = 33} `shouldBe` False

    it "Un auto marca Ferrari que tiene 130 segundos de tiempo en pista con desgaste de ruedas 50 y chasis 30 está en buen estado" $ do
      estaEnBuenEstado autoFerrari {tiempoDeCarrera = 130, desgasteRuedas = 50, desgasteChasis = 30} `shouldBe` True

    it "Un auto marca Ferrari que tiene 15 segundos de tiempo en pista con desgaste de ruedas 50 y chasis 45 no está en buen estado" $ do
      estaEnBuenEstado autoFerrari {tiempoDeCarrera = 15, desgasteRuedas = 50, desgasteChasis = 45} `shouldBe` False

    it "Un auto marca Ferrari que tiene 150 segundos de tiempo en pista con desgaste de ruedas 70 y chasis 30 no está en buen estado" $ do
      estaEnBuenEstado autoFerrari {tiempoDeCarrera = 150, desgasteRuedas = 70, desgasteChasis = 30} `shouldBe` False

  describe "La función noDaMas funciona correctamente" $ do
    it "Un auto de marca Ferrari con desgaste de ruedas 20 y chasis 90 no da más" $ do
      noDaMas autoFerrari {desgasteRuedas = 20, desgasteChasis = 90} `shouldBe` True

    it "Un auto de marca Ferrari con desgaste de chasis 20 da para más" $ do
      noDaMas autoFerrari {desgasteRuedas = 0, desgasteChasis = 20} `shouldBe` False

    it "Un auto de marca Lamborghini con desgaste de ruedas 90 y chasis 20 no da más" $ do
      noDaMas autoLamborghini {desgasteRuedas = 90, desgasteChasis = 20} `shouldBe` True

    it "Un auto de marca Lamborghini sin desgaste no da más (debería ser False)" $ do
      noDaMas autoLamborghini `shouldBe` False

  describe "La función esUnChiche funciona" $ do
    it "Un auto marca Lamborghini es un chiche" $ do
      esUnChiche autoLamborghini `shouldBe` True

    it "Un auto de marca Lamborghini con desgaste de ruedas 90 y chasis 20 no es un chiche" $ do
      esUnChiche autoLamborghini {desgasteRuedas = 90, desgasteChasis = 20} `shouldBe` False

    it "Un auto de marca Ferrari con desgaste de ruedas 20 y chasis 90 no es un chiche" $ do
      esUnChiche autoFerrari {desgasteRuedas = 20, desgasteChasis = 90} `shouldBe` False

    it "Un auto de marca Ferrari es un chiche" $ do
      esUnChiche autoFerrari `shouldBe` True

  describe "La función esUnaJoya funciona" $ do
    it "Un auto de marca Peugeot es una joya" $ do
      esUnaJoya autoPeugeot `shouldBe` True

    it "Un auto de marca Ferrari no es una joya" $ do
      esUnaJoya autoFerrari `shouldBe` False

  describe "La función nivelDeChetez funciona" $ do
    it "Un auto marca Ferrari tiene un nivel de chetez igual a 180" $ do
      nivelDeChetez autoFerrari `shouldBe` 180

  describe "La función supercalifragilisticaespialidosa funciona" $ do
    it "Un auto de marca Ferrari, tiene esta característica con un valor de 7" $ do
      supercalifragilisticaespialidosa autoFerrari `shouldBe` 7

  describe "La función riesgoDelAuto funciona" $ do
    it "Un auto de marca Lamborghini tiene de riesgoso un valor de 29.2" $ do
      riesgoDelAuto autoLamborghini `shouldBe` 29.2

    it "Un auto de marca Fiat tiene de riesgoso un valor de 237.6" $ do
      riesgoDelAuto autoFiat `shouldBe` 237.6


  describe "La funcion repararAuto funciona correctamente" $ do
    it "Un auto de marca Fiat se repara, obteniendo 0 desgaste en ruedas y 4,95 en chasis " $ do
      repararAuto autoFiat `shouldBe` autoFiat{desgasteRuedas = 0, desgasteChasis = 4.95} 
      
    it "Un auto Ferrari se repara, manteniendo su desgaste en 0 en total" $ do
      repararAuto autoFerrari `shouldBe` autoFerrari{desgasteChasis = 0, desgasteRuedas = 0}
    
  describe "La funcion penalidadDeTiempo funciona correctamente" $ do
    it "se le aplica una penalidad de 20 segundos un auto de marca ferrari con tiempo 10 segundos en pista, obteniendo un tiempo total de 30 segundos"  $ do
      penalidadDeTiempo autoFerrari {tiempoDeCarrera = 10} 20 `shouldBe` autoFerrari{tiempoDeCarrera = 30}
      
    it "se le aplica una penalidad de 0 segundos a un auto ferrari, manteniendo su tiempo de carrera" $ do
      penalidadDeTiempo autoFerrari {tiempoDeCarrera = 10} 0 `shouldBe` autoFerrari{tiempoDeCarrera = 10}
      
  describe "La funcion ponerNitro funciona correctamente" $ do
    it "se le pone nitro a un auto fiat, obteniendo una velocidad maxima de 42,8" $ do 
      ponerNitro autoFiat `shouldBe` autoFiat{velocidadMaxima = 52.8}
      
    it "se le pone nitro a un auto Fiat con velocidad maxima 0, manteniendo su velocidad maxima" $ do 
      ponerNitro autoFiat {velocidadMaxima = 0} `shouldBe` autoFiat {velocidadMaxima = 0}
     
    
  describe "La funcion bautizarAuto funciona correctamente" $ do
    it "Se bautiza un auto Lamborghini con el apodo El diablo" $ do
      bautizarAuto autoLamborghini "El diablo"  `shouldBe` autoLamborghini {apodos = apodos autoLamborghini ++ ["El diablo"]} 
      
    it "se bautiza como El diablo a un auto marca Lamborghini sin apodos" $ do
      bautizarAuto autoLamborghini{apodos = []} "El diablo" `shouldBe` autoLamborghini{apodos = ["El diablo"]}


  describe "La funcion desarmadero funciona correctamente" $ do
    it "se Lleva a un desarmadero a un auto marca Fiat para cambiar por marca Tesla y modelo X, obteniendo un auto con marca Tesla" $ do
      marca (desarmadero "Tesla" "X" autoFiat) `shouldBe` "Tesla"

    it "se Lleva a un desarmadero a un auto marca Fiat para cambiar por marca Tesla y modelo X, obteniendo un auto con marca X" $ do
      modelo (desarmadero "Tesla" "X" autoFiat) `shouldBe` "X" 

    it "se Lleva a un desarmadero a un auto marca Fiat para cambiar por marca Tesla y modelo X, obteniendo un auto con solo el apodo Nunca taxi" $ do
      apodos (desarmadero "Tesla" "X" autoFiat) `shouldBe` ["Nunca taxi"]
    
 
  describe "La funcion transitarCurva funciona" $ do
    it "Transitar una curva peligrosa  con un auto marca Ferrari deja el desgaste de las ruedas en 15" $ do
     desgasteRuedas (transitarCurva curvaPeligrosa autoFerrari) `shouldBe` 15
    it "Transitar una curva peligrosa  con un auto marca Ferrari Mantiene el desgaste de chasis en 0" $ do
      desgasteChasis (transitarCurva curvaPeligrosa autoFerrari) `shouldBe` 0
    it "Transitar una curva peligrosa  con un auto marca Peugeot deja el tiempo en pista es de 15" $ do
      tiempoDeCarrera (transitarCurva curvaPeligrosa autoPeugeot) `shouldBe` 15
    it "Transitar una curva tranca  con un auto marca Ferrari deja el desgaste de ruedas en 15" $  do
      desgasteRuedas (transitarCurva curvaTranca autoFerrari) `shouldBe` 15
    it "Transitar una curva tranca  con un auto marca Ferrari mantiene el desgaste de chasis en 0" $ do
      desgasteChasis (transitarCurva curvaTranca autoFerrari) `shouldBe` 0
    it "Transitar una curva tranca  con un auto marca Peugeot deja el tiempo en pista en 27.5" $ do
      tiempoDeCarrera (transitarCurva curvaTranca autoPeugeot) `shouldBe` 27.5


  describe "La funcion paraEntendidos funciona correctamente" $ do
    it "Un auto Ferrari con un tiempo de carrera de 201 otro igual pero con un tiempo de 200 no son para entendidos" $ do        
      paraEntendidos [autoFerrari{tiempoDeCarrera = 201}, autoFerrari{tiempoDeCarrera = 200}] `shouldBe` False
      
    it "Un auto Ferrari con un tiempo de carrera de 200 y un otro Peugeot no son para entendidos" $ do
      paraEntendidos [autoFerrari{tiempoDeCarrera = 201}, autoPeugeot] `shouldBe` False
      
    it "Un auto Ferrari con un tiempo de carrera de 200 y otro Lamborghini con tiempo también de 200 son para entedidos" $ do
      paraEntendidos [autoFerrari{tiempoDeCarrera = 200}, autoLamborghini{tiempoDeCarrera = 200}] `shouldBe` True

  describe "La funcion TransitarTramoRecto funciona corrrectamente" $ do
    it "Transitar un tramo retro classic con un auto marca Ferrari deja el desgaste de chasis de 7.15" $ do 
      desgasteChasis (transitarTramoRecto tramoRectoClassic autoFerrari) `shouldBe`  7.15
    it "Transitar un tramo retro classic con un auto marca Ferrari deja el tiempo en pista en 11" $ do 
      tiempoDeCarrera (transitarTramoRecto tramoRectoClassic autoFerrari) `shouldBe` 11
    it "Transitar un tramito con un auto marca Ferrari deja un desgaste de chasis de 2.6" $ do 
      desgasteChasis (transitarTramoRecto tramito autoFerrari) `shouldBe`  2.6
    it "Transitar un tramito con un auto marca Ferrari deja el tiempo en pista en 4" $ do 
      tiempoDeCarrera (transitarTramoRecto tramito autoFerrari) `shouldBe` 4


  describe "la funcion transitarZigZag funciona correctamente" $ do
    it "Transitar un tramo zigZagLoco con un auto marca Ferrari deja un desgaste de chasis de 5" $ do 
      desgasteChasis (transitarZigZag zigZagLoco autoFerrari) `shouldBe` 5
    it "Transitar un tramo zigZagLoco con un auto marca Ferrari deja un desgaste de ruedas de 32.5" $ do
      desgasteRuedas (transitarZigZag zigZagLoco autoFerrari) `shouldBe` 32.5
    it "Transitar un tramo zigZagLoco con un auto marca Ferrari deja al tiempo en pista en 15" $ do
      tiempoDeCarrera (transitarZigZag zigZagLoco autoFerrari) `shouldBe` 15
    it "Transitar un tramo casiCurva con un auto marca Ferrari deja  un desgaste de chasis de 5" $ do
      desgasteChasis (transitarZigZag casiCurva autoFerrari) `shouldBe` 5
    it "Transitar un tramo casiCurva con un auto marca Ferrari deja un desgaste de ruedas de 6.5" $ do
      desgasteRuedas (transitarZigZag casiCurva autoFerrari) `shouldBe` 6.5
    it "Transitar un tramo casiCurva con un auto marca Ferrari deja el tiempo en pista en 3" $ do
      tiempoDeCarrera (transitarZigZag casiCurva autoFerrari) `shouldBe` 3

  describe "La funcion transitarRuloEnElAire funciona correctamente" $ do
    it "Transitar un tramo ruloClasico con un auto marca Ferrari deja  un desgaste de chasis de 0" $ do
      desgasteChasis (transitarRuloEnElAire ruloClasico autoFerrari) `shouldBe` 0
    it "Transitar un tramo ruloClasico con un auto marca Ferrari deja un desgaste de ruedas de 19.5" $ do
      desgasteRuedas (transitarRuloEnElAire ruloClasico autoFerrari) `shouldBe` 19.5
    it "Transitar un tramo ruloClasico con  un auto marca Ferrari deja un tiempo en pista de 1" $ do
      tiempoDeCarrera (transitarRuloEnElAire ruloClasico autoFerrari) `shouldBe` 1
    it "Transitar un tramo deseoDeMuerte con un auto marca Ferrari deja un desgaste de chasis de 0" $ do
      desgasteChasis (transitarRuloEnElAire deseoDeMuerte autoFerrari) `shouldBe` 0
    it "Transitar un tramo deseoDeMuerte con un auto marca Ferrari deja un desgaste de ruedas de 39.0" $ do
      desgasteRuedas (transitarRuloEnElAire deseoDeMuerte autoFerrari) `shouldBe` 39.0
    it "Transitar un tramo deseoDeMuerte con un auto marca Ferrari deja un tiempo en pista de 2" $ do
      tiempoDeCarrera (transitarRuloEnElAire deseoDeMuerte autoFerrari) `shouldBe` 2



        
  describe "La funcion NivelDeJoyez funciona correctamente" $ do
    it "Un auto Ferrari, un auto Peugeot con un tiempo de carrera de 49 y un auto Peugeot con un tiempo de 50, da como nivel de joyez, 3" $ do
      nivelDeJoyez [autoFerrari, autoPeugeot {tiempoDeCarrera = 49}, autoPeugeot {tiempoDeCarrera = 50}] `shouldBe` 3
  
  describe "la funcion paraEntendidos funciona correctamente" $ do
    it "Un auto Ferrari con un tiempo de carrera de 201 y un otro igual pero con un tiempo de 200 no son para entendidos" $ do
      paraEntendidos [autoFerrari{tiempoDeCarrera = 201}, autoFerrari{tiempoDeCarrera = 200}] `shouldBe` False
    it "Un auto Ferrari con un tiempo de carrera de 200 y otro Peugeot no son para entendidos" $ do
      paraEntendidos [autoPeugeot, autoFerrari{tiempoDeCarrera = 200}] `shouldBe` False
    it "Un auto Ferrari con un tiempo de carrera de 200 y otro Lamborghini con tiempo también de 200 son para entendidos" $ do 
      paraEntendidos [autoFerrari{tiempoDeCarrera = 200}, autoLamborghini{tiempoDeCarrera = 200}] `shouldBe` True


------------------------------------------------------------------------------------------
------------------------------------------------------------------------------------------
------------------------------------------------------------------------------------------

  describe "La funcion agregarAutoAEquipo funciona bien" $ do
    it "Al agregar un Ferrari (costo 65000) a un equipo con presupuesto 70000, el Ferrari se incropora al equipo" $ do
      autos (agregarAutoAEquipo alpine{presupuesto = 70000} autoFerrari) `shouldBe` [autoFerrari]



    it "Al agregar un Fiat (costo 44000) a un equipo con presupuesto 50000 que ya tiene un Peugeot, se agrega el Fiat reduciendo se presupuesto" $ do
      agregarAutoAEquipo alpine{presupuesto = 50000, autos = [autoPeugeot]} autoFiat `shouldBe` alpine{presupuesto = 6000, autos = [autoFiat, autoPeugeot]}




    it "Al intentar agregar un Lamborghini (costo 73000) a un equipo con presupuesto 70000, este no debe ser agregado y el presupeusto se debe mantener" $ do
      agregarAutoAEquipo alpine{presupuesto = 70000, autos = []} autoLamborghini `shouldBe` alpine{presupuesto = 70000, autos = []}

-- creo q un let no estaria mal, asi como q crear un equipo y desp solo hacer el it, xq sino esto de modificar "alpine" qda medio raro



  describe "La funcion reparacionDeEquipo funciona bien" $ do
    it "Si se repara un equipo con un Ferrari (chasis 10), un Lamborghini (chasis 20) con un presupuesto de 20000, El Ferrari queda con chasis 1.5 (reducción de 8.5 * 500 = 4250), Lamborghini con chasis 3 (reducción de 17 * 500 = 8500), presupuesto 7250" $ do
      repararEquipo alpine{presupuesto = 20000, autos = [autoFerrari{desgasteChasis = 10}, autoLamborghini{desgasteChasis = 20}]} `shouldBe` alpine {presupuesto = 7250, autos = [autoFerrari {desgasteChasis = 1.5, desgasteRuedas = 0}, autoLamborghini {desgasteChasis = 3, desgasteRuedas = 0}]}

    it "Si se repara un equipo con un Fiat (chasis 50) y presupuesto 10000; el Ferrari queda con chasis 1.5 (reducción de 8.5 * 500 = 4250), Lamborghini con chasis 3 (reducción de 17 * 500 = 8500), presupuesto 7250 " $ do
      repararEquipo alpine{presupuesto = 10000, autos = [autoFiat{desgasteChasis = 50}]} `shouldBe` alpine {presupuesto = 10000, autos = [autoFiat{desgasteChasis = 50}]}


  describe "La funcion optimizarAutos funciona correctamente" $ do
    it "Se otimiza un equipo con un Ferrari, un Lamborghini y presupuesto 20000; da como resultado, un Ferrari que queda con velocidad máxima 78 m/s (65 + 20% = 78), un Lamborghini con velocidad máxima  87.6 m/s (73 + 20% = 87.6), presupuesto $6200 (20000 - (65 + 73) * 100 = 6200). " $ do
      optimizarEquipo alpine{presupuesto = 20000, autos = [autoFerrari, autoLamborghini]} `shouldBe` alpine {presupuesto = 6200, autos = [autoFerrari{velocidadMaxima = 78 },autoLamborghini{velocidadMaxima = 87.6}]}
    
    it "Se optimiza un equipo con un Ferrari, un Lamborghini y presupuesto 10000; y da como resultado un Ferrari que queda con velocidad máxima 78 m/s (65 + 20% = 78), Lamborghini con velocidad máxima  73m/s, presupuesto $3500 (10000 - 65 * 100 = 3500). " $ do
      optimizarEquipo alpine{presupuesto = 10000, autos = [autoFerrari, autoLamborghini]} `shouldBe` alpine {presupuesto = 3500, autos = [autoFerrari{velocidadMaxima = 78 },autoLamborghini{velocidadMaxima = 73}]}



  describe "La funcion ferrarizar funciona correctamente" $ do 
    it "Se ferrariza un equipo con un Peugeot, un Lamborghini y presupuesto 20000, esperando  que ambos autos pasan a tener marca Ferrari, modelo F50 y único apodo Nunca Taxi. El presupuesto restante es de $13000" $ do
      ferrarizarEquipo alpine{autos = [autoPeugeot, autoLamborghini], presupuesto = 20000} `shouldBe` alpine{autos = [autoPeugeot{modelo = "F50", apodos = ["Nunca taxi"], marca = "Ferrari"}, autoLamborghini{marca = "Ferrari", modelo = "F50", apodos = ["Nunca taxi"]}], presupuesto = 13000}
    it "Se ferrariza un equipo con un Peugeot, un Lamborghini y presupuesto 4000, esperando que el Peugeot pasa a tener marca Ferrari, modelo F50 y único apodo Nunca Taxi, el Lamborghini queda igual (porque no alcanza el presupuesto). El presupuesto restante es de $500" $ do
      ferrarizarEquipo alpine{autos = [autoPeugeot, autoLamborghini], presupuesto = 4000} `shouldBe` alpine{autos = [autoPeugeot{marca = "Ferrari", modelo = "F50", apodos = ["Nunca taxi"]}, autoLamborghini], presupuesto = 500}
    it "Se ferrariza un equipo con un Peugeot, una Ferrari, un Lamborghini y presupuesto 20000, esperando  dos Ferraris con modelo F50 y único apodo Nunca Taxi, y un Ferrari cuyos apodos son La nave, El fierro, Ferrucho. El presupuesto restante es de $13000" $ do
      ferrarizarEquipo alpine{autos = [autoPeugeot, autoLamborghini, autoFerrari], presupuesto = 20000} `shouldBe` alpine{autos = [autoPeugeot{marca= "Ferrari", modelo = "F50", apodos = ["Nunca taxi"]}, autoLamborghini{marca= "Ferrari", modelo = "F50", apodos = ["Nunca taxi"]}, autoFerrari], presupuesto = 13000}

  



  describe "La funcion costoDeReparacionDeEquipo funciona correctamente" $ do
    it "Se calcula el costo de reparación de un equipo con Ferrari (chasis 10), Lamborghini (chasis 20), siendo 12750" $ do
      costoDeReparacionDeEquipo alpine{autos = [autoFerrari{desgasteChasis = 10}, autoLamborghini{desgasteChasis=20}]} `shouldBe` 12750
    it "Se calcula  el costo de reparación de un equipo con Fiat (chasis 50), Peugeot (chasis 0), siendo 21250" $ do
      costoDeReparacionDeEquipo alpine{ autos = [autoFiat{desgasteChasis = 50}, autoPeugeot{desgasteChasis=0}]} `shouldBe` 21250

  describe "La funcion peganLaVueltaConEliminacion funciona correctamente" $ do
    it "Una Ferrari y un Peugeot con desgaste 79 de ruedas pegan la vuelta a una pista vueltaALaManzana. La Ferrari resultante tiene tiempo de carrera de 9,6 (2 segundos por cada tramo recto, y 0,4 segundos por cada curva)" $ do
      tiempoDeCarrera (head(peganLaVueltaConEliminacion (tramosPista vueltaALaManzana) [autoFerrari, autoPeugeot{desgasteRuedas = 79}] )) `shouldBe` 9.6
    it "Una Ferrari y un Peugeot con desgaste 79 de ruedas pegan la vuelta a una pista vueltaALaManzana.El Peugeot resultante tiene tiempo de carrera de 11.7 que corresponde a los primeros seis tramos, pues luego de la tercera curva ya no da más y deja de avanzar." $ do
      tiempoDeCarrera ((peganLaVuelta (tramosPista vueltaALaManzana) [autoFerrari, autoPeugeot{desgasteRuedas = 79}] ) !! 1) `shouldBe` 11.7
 

  describe "La funcion jugarCarrera funciona correctamente" $ do
    it "Una Ferrari, un Peugeot y un Fiat, corren una carrera en cabaGP; el ganador sera el Peugeot" $ do
      marca (head (last (jugarCarrera cabaGP [autoFiat, autoPeugeot, autoFerrari]))) `shouldBe` "Peugeot"
    
    it "Haciendo la misma carrera, el tiempo parcial de del primero en la segunda vuelta es de 13.75" $ do
      tiempoDeCarrera (last ((jugarCarrera cabaGP [autoFiat, autoPeugeot, autoFerrari]) !! 1)) `shouldBe` 13.75
    
    it "Haciendo la misma carrera, los autos que quedan en pie terminada la carrera es solo 1, el ganador." $ do
      length (last (jugarCarrera cabaGP [autoFiat, autoPeugeot, autoFerrari])) `shouldBe` 1
