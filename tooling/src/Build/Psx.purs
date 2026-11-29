module Build.Psx (main) where

import Effect (Effect)
import Prelude (Unit)
import Psx.Cli as Cli

main :: Effect Unit
main = Cli.main
