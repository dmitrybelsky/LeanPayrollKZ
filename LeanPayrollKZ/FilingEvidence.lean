import LeanPayrollKZ.Authority
namespace Payroll.Domain
open Lean

-- A filing revision is a submission number. The edition is an independent
-- SONO build number or ISNA revisionUid, read from every declaration file.
private def checkTemplate (j : Json) : R Unit := do
  let scope := j.getObjValD "scope"
  let trust := j.getObjValD "trust"
  let registry := trust.getObjValD "registry"
  let receipt := j.getObjValD "receipt"
  let today ← nat trust "asOf"
  let day ← nat receipt "signedOn"
  let cutoff ← nat scope "asOf"
  let year := cutoff / 10000
  ensure (civilStamp today && civilStamp day && validDate cutoff && cutoff ≤ day && day ≤ today &&
    (← nat registry "asOf") == today && (← str registry "environment") == "production")
  let entries ← rows registry "filings"
  let [entry] := (entries.filter fun r =>
    r.getObjValD "scope" == scope && r.getObjValD "revision" == receipt.getObjValD "revision")
    | throw "unconfirmedEdition"
  let start ← nat entry "start"
  let stop ← nat entry "end"
  let confirmed ← nat entry "confirmedOn"
  discard (payText entry "source")
  ensure (civilStamp start && civilStamp stop && civilStamp confirmed &&
    start ≤ day && day ≤ stop && confirmed ≤ day &&
    entry.getObjValD "artifacts" == j.getObjValD "artifacts")
  let t ← j.getObjVal? "template"
  let edition ← payText t "edition"
  let digest ← payText t "sha256"
  ensure (entry.getObjValD "template" == t && (← nat t "year") == year &&
    (← str t "format") == (if year < 2026 then "sono" else "isna") &&
    Transport.lowerHex digest && digest != (← str j "manifest"))
  let artifacts ← (j.getObjValD "artifacts").getObj?
  let versions ← (j.getObjValD "editions").getObj?
  ensure (artifacts.size == versions.size && has (j.getObjValD "artifacts") "declaration")
  for (k,v) in artifacts.fold (fun acc k v => (k,v)::acc) [] do
    let hash ← v.getStr?
    ensure (Transport.lowerHex hash && hash != digest && (j.getObjValD "editions").getObjValD k == toJson edition)

def templateVerified (j : Json) : Bool := (checkTemplate j).isOk

end Payroll.Domain
