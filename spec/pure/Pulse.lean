namespace Spec.Pulse

def periodMs : UInt32 := 500

def after (count : Nat) : IO Unit :=
  for _ in [:count] do IO.sleep periodMs

end Spec.Pulse
