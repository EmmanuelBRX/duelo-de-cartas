module Suporte where

data TipoSuporte
    = CartaForca
    | CartaEscudo
    | CartaCura
    deriving (Show, Eq)

data InventarioSuporte = InventarioSuporte
    { forcaDisponivel  :: Bool
    , escudoDisponivel :: Bool
    , curaDisponivel   :: Bool
    } deriving (Show, Eq)

inventarioInicial :: InventarioSuporte
inventarioInicial = InventarioSuporte True True True

suporteDisponivel :: TipoSuporte -> InventarioSuporte -> Bool
suporteDisponivel CartaForca = forcaDisponivel
suporteDisponivel CartaEscudo = escudoDisponivel
suporteDisponivel CartaCura = curaDisponivel

consumirSuporte :: TipoSuporte -> InventarioSuporte -> InventarioSuporte
consumirSuporte CartaForca inventario =
    inventario { forcaDisponivel = False }

consumirSuporte CartaEscudo inventario =
    inventario { escudoDisponivel = False }

consumirSuporte CartaCura inventario =
    inventario { curaDisponivel = False }
