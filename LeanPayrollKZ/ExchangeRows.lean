import LeanPayrollKZ.RuleInput

namespace Payroll.Domain
open Lean
namespace Transport

structure Item where
  id : String
  digest : String
  version : Nat

structure Row where
  id : String
  digest : String
  version : Nat
  attempt : Nat
  status : String
  receipt : String
  code : String := ""

def parseItem (j : Json) : R Item := do
  return { id := ← str j "id", digest := ← str j "digest", version := ← nat j "version" }

def parseRow (j : Json) : R Row := do
  return { id := ← str j "id", digest := ← str j "digest", version := ← nat j "version",
           attempt := ← nat j "attempt", status := ← str j "status", receipt := ← str j "receipt", code := ← opt j "code" "" }

def nonblank (s : String) : Bool := s.trim != "" && s == s.trim

def lowerHex (s : String) : Bool :=
  s.length == 64 && s.all (fun c => c.isDigit || ('a' ≤ c && c ≤ 'f'))

def validItem (i : Item) : Bool :=
  nonblank i.id && lowerHex i.digest && i.version != 0

def baseOf (r : Row) : Item := { id := r.id, digest := r.digest, version := r.version }

def validRow (r : Row) : Bool :=
  validItem (baseOf r) && (r.status == "rejected" || r.code == "") && r.attempt != 0 &&
    (if r.status == "pending" then r.receipt == ""
     else if r.status == "accepted" || r.status == "rejected" then nonblank r.receipt
     else false)

def mkPending (i : Item) (attempt : Nat) : Row :=
  { id := i.id, digest := i.digest, version := i.version,
    attempt := attempt, status := "pending", receipt := "" }

def rowJson (r : Row) : Json := obj <| (if r.code == "" then [] else [("code",toJson r.code)]) ++ [
  ("id", toJson r.id), ("digest", toJson r.digest), ("version", toJson r.version),
  ("attempt", toJson r.attempt), ("status", toJson r.status), ("receipt", toJson r.receipt)]

def withoutAnswers (i : Item) : Option Row → R (Row × Bool)
  | none => do
    ensure (i.version == 1) "invalidVersion"
    return (mkPending i 1, true)
  | some p => do
    if i.version == p.version then
      ensure (i.digest == p.digest) "conflictingDigest"
      if p.status == "pending" || p.status == "accepted" || (p.status == "rejected" && p.code != "temporary") then
        return (p, false)
      else if p.status == "rejected" then
        return ({ p with attempt := p.attempt + 1, status := "pending", receipt := "", code := "" }, true)
      else
        throw "invalidPrior"
    else
      ensure ((p.status == "accepted" || p.status == "rejected") &&
        i.version == p.version + 1) "invalidVersion"
      return (mkPending i 1, true)

def applyAnswer (p a : Row) : R Row := do
  ensure (a.id == p.id && a.version == p.version && a.digest == p.digest) "answerMismatch"
  ensure (a.attempt == p.attempt) "staleAttempt"
  if p.status == "pending" then
    return { p with status := a.status, receipt := a.receipt, code := a.code }
  else
    ensure (p.status == a.status && p.receipt == a.receipt && p.code == a.code) "contradictingTerminal"
    return p

end Transport
open Transport

def exchangeRows (j : Json) : R Json := do
  let batchJson ← rows j "batch"
  let priorJson ← rows j "prior"
  let answerJson ← rows j "answers"
  ensure (!batchJson.isEmpty) "emptyBatch"
  let batch ← batchJson.mapM parseItem
  ensure (batch.all validItem) "invalidBatch"
  let mut prior : Std.HashMap String Row := {}
  for p in ← priorJson.mapM parseRow do
    ensure (validRow p && !prior.contains p.id) "invalidPrior"
    prior := prior.insert p.id p
  let mut answers : Std.HashMap String Row := {}
  for a in ← answerJson.mapM parseRow do
    ensure (validRow a && a.status != "pending") "invalidAnswer"
    ensure (!answers.contains a.id) "duplicateAnswer"
    answers := answers.insert a.id a
  let mut ids : Std.HashSet String := {}
  let mut receipts : Std.HashSet String := {}
  let mut result := #[]
  let mut send := #[]
  let mut review := #[]
  for b in batch, raw in batchJson do
    ensure (!ids.contains b.id) "duplicateBatchId"
    ids := ids.insert b.id
    let (r,dispatch) ← if answerJson.isEmpty then do
      let next ← withoutAnswers b prior[b.id]?
      if let some prev := prior[b.id]? then
        if b.version > prev.version && has raw "previousPayload" then
          ensure (raw.getObjValD "previousPayload" != raw.getObjValD "payload") "unchangedRevision"
        if next.2 && ((nat raw "due").toOption.any (· < ((nat j "today").toOption.getD 0))) then
          review := review.push b.id
          pure (prev,false)
        else pure next
      else pure next
    else do
      let some p := prior[b.id]? | throw "priorRequired"
      ensure (b.digest == p.digest && b.version == p.version) "batchMismatch"
      match answers[b.id]? with
      | none => pure (p,false)
      | some a => pure (← applyAnswer p a,false)
    if r.receipt != "" then
      ensure (!receipts.contains r.receipt) "duplicateReceipt"
      receipts := receipts.insert r.receipt
    if dispatch then send := send.push b.id
    result := result.push (rowJson r)
    prior := prior.erase b.id
    answers := answers.erase b.id
  ensure prior.isEmpty "unknownPrior"
  ensure answers.isEmpty "unknownAnswer"
  let reply := obj [("rows",toJson result),("send",toJson send)]
  return if review.isEmpty then reply else reply.setObjVal! "review" (toJson review)

end Payroll.Domain
