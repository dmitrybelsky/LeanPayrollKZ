import LeanPayrollKZ.ExchangeRows
import LeanPayrollKZ.Execution

namespace Payroll.Domain
open Lean

-- The adapter supplies facts from the actual verified bytes and a separately pinned
-- authorisation register. A signature by itself says nothing about the signer's role.
-- A 2027 annual return can be acknowledged in the following calendar year.
def civilStamp (n : Nat) : Bool :=
  let y := n / 10000
  let m := n / 100 % 100
  let d := n % 100
  2023 ≤ y && y ≤ 2028 && m ≥ 1 && d ≥ 1 && d ≤ (monthLengths y)[m-1]?.getD 0

private def verifyGrant (context message scope : Json) (purpose role manifest : String) : R Unit := do
  let registry := context.getObjValD "registry"
  let key ← payText context "key"
  let payload ← payText context "payload"
  let today ← nat context "asOf"
  let day ← nat message "signedOn"
  let signer ← payText message "signer"
  let rev ← nat message "revision"
  ensure (civilStamp today && civilStamp day && day ≤ today && rev > 0 &&
    (← nat registry "asOf") == today && (← str registry "environment") == "production" &&
    (← str message "purpose") == purpose &&
    [key, payload, manifest].all Transport.lowerHex)
  let mut candidates := #[]
  for g in ← rows registry "grants" do
    if g.getObjValD "key" != toJson key then continue
    -- A fingerprint cannot name another principal, even in a different role.
    ensure ((← payText g "signer") == signer)
    if g.getObjValD "purpose" != toJson purpose || g.getObjValD "scope" != scope then continue
    let start ← nat g "start"
    let stop ← nat g "end"
    ensure (civilStamp start && civilStamp stop && start ≤ stop)
    if start ≤ day && day ≤ stop then candidates := candidates.push g
  ensure (candidates.size == 1)
  let g := candidates[0]!
  if has g "revokedOn" then
    let revoked ← nat g "revokedOn"
    ensure (civilStamp revoked && revoked > today)
  ensure ((← str g "role") == role && (← payText g "signer") == signer &&
    (← nat g "signedOn") == day && (← nat g "revision") == rev &&
    (← str g "payload") == payload && (← str g "manifest") == manifest)

def signedGrant (context message scope : Json) (purpose role manifest : String) : Bool :=
  (verifyGrant context message scope purpose role manifest).isOk

end Payroll.Domain
