import Lean.Data.Json

def main : IO Unit := do
  let _ ← (← IO.getStdin).getLine
  IO.println (Lean.Json.mkObj [("error", .str "notImplemented")]).compress
