import LeanPayrollKZ.ZupEpf

namespace Payroll.Domain.ZupResume
open Lean

private def serial (ym : Nat) := ym/100 * 12 + ym%100 - 1

-- The file set can arrive out of order. A resume cursor only acknowledges
-- a continuous chain, never the largest page number present on disk.
def plan (input : Json) : R Json := do
  let scope ← input.getObjVal? "scope"
  let first := serial (← nat scope "start")
  let last := serial (← nat scope "stop")
  ensure (first ≤ last && first ≥ 2025*12 && last < 2027*12) "epfPeriod"
  let names : List String ← field scope "selectors"
  let run ← str input "run"
  let size ← nat scope "pageSize"
  ensure (size ≥ 1 && size ≤ 5000 && ZupEpf.uuid run && !names.isEmpty && names.eraseDups == names) "epfResumeScope"
  let mut reader := ""
  let mut seen : Std.TreeMap (Nat × String × Nat) Json := {}
  let mut duplicates := 0
  for p in ← rows input "parts" do
    ensure ((← str p "run") == run) "epfMixedExport"
    for k in ["organization","configuration","release","platform","snapshot","pageSize","scopeId"] do
      ensure ((← p.getObjVal? k) == (← scope.getObjVal? k)) "epfResumeScope"
    let account ← str p "reader"
    ensure (ZupEpf.uuid account && (reader.isEmpty || reader == account)) "epfReaderChanged"
    reader := account
    let month ← nat p "month"
    let name ← str p "selector"
    let n ← nat p "number"
    ensure (month%100 ≥ 1 && month%100 ≤ 12 && first ≤ serial month && serial month ≤ last &&
      names.contains name && n > 0) "epfPartScope"
    let count ← nat p "count"
    let more : Bool ← field p "more"
    let readable : Bool ← field p "canRead"
    let status ← str p "status"
    ensure (readable == (status != "denied") && ["denied","query","scope","unsupported","ok"].contains status &&
      (status == "ok" || (count == 0 && !more && n == 1))) "epfRightsConflict"
    ensure (count ≤ size && (!more || count == size) && (n == 1 || count > 0)) "epfPartCount"
    let key := (month,name,n)
    if let some old := seen.get? key then
      ensure (old == p) "epfPartConflict"
      duplicates := duplicates + 1
    else
      seen := seen.insert key p
  let mut jobs := #[]
  let mut coverage := #[]
  let mut blocked := false
  let mut allRows := 0
  let mut accepted := 0
  for idx in [first:last+1] do
    let ym := idx/12 * 100 + idx%12 + 1
    for name in names do
      let mut previous := ""
      let mut visible := 0
      let mut access := "missing"
      for n in [1:seen.size+2] do
        let some p := seen.get? (ym,name,n) | do
          jobs := jobs.push (obj [("month",toJson ym),("selector",toJson name),("number",toJson n),("previous",toJson previous)])
          break
        ensure ((← str p "previous") == previous) "epfPartChain"
        previous ← str p "hash"
        accepted := accepted + 1
        visible := visible + (← nat p "count")
        if !(← field p "more") then
          let status ← str p "status"
          if status != "ok" then
            blocked := true
            access := status
          else access := if visible == 0 then "empty" else "visible"
          break
        access := "partial"
      allRows := allRows + visible
      coverage := coverage.push (obj [("month",toJson ym),("selector",toJson name),
        ("count",toJson visible),("access",toJson access)])
  ensure (accepted == seen.size) "epfPartGap"
  let task := obj [("run",toJson run),("scope",scope),("snapshot",toJson (← str scope "snapshot")),
    ("reader",toJson reader),("jobs",toJson jobs)]
  return obj [("task",task),("status",toJson (if blocked then "blocked" else if jobs.isEmpty then "unverified" else "incomplete")),
    ("coverage",toJson coverage),("rowCount",toJson allRows),("duplicateParts",toJson duplicates),("payrollVerified",toJson false)]

-- The second report must be pinned by the caller. A matching reader or run
-- cannot independently corroborate the first reader's visible row set.
def compare (input : Json) : R Json := do
  let current ← input.getObjVal? "current"
  let control ← input.getObjVal? "reference"
  ensure ((← str current "status") == "unverified" &&
    (← str control "status") == "unverified") "epfIncompleteControl"
  let a ← current.getObjVal? "task"
  let b ← control.getObjVal? "task"
  ensure ((← a.getObjVal? "scope") == (← b.getObjVal? "scope")) "epfControlScope"
  ensure (ZupEpf.uuid (← str b "reader") && ZupEpf.uuid (← str b "run") &&
    (← str a "run").toLower != (← str b "run").toLower &&
    (← str a "reader").toLower != (← str b "reader").toLower) "epfSelfControl"
  let visible ← rows current "coverage"
  let expected ← rows control "coverage"
  ensure (visible.length == expected.length && !visible.isEmpty && (← rows b "jobs").isEmpty) "epfControlScope"
  let mut coverage := #[]
  let mut agrees := true
  let mut total := 0
  for (entry,ref) in visible.zip expected do
    ensure ((← nat entry "month") == (← nat ref "month") &&
      (← str entry "selector") == (← str ref "selector")) "epfControlScope"
    let count ← nat ref "count"
    ensure ((← str ref "access") == (if count == 0 then "empty" else "visible")) "epfIncompleteControl"
    total := total + count
    let mut issues := #[]
    for (key,issue) in [("count","rowCountMismatch"),("active","activeCountMismatch"),
        ("keysSHA256","keyMismatch"),("contentSHA256","contentMismatch")] do
      if (← entry.getObjVal? key) != (← ref.getObjVal? key) then issues := issues.push issue
    if !issues.isEmpty then agrees := false
    coverage := coverage.push ((entry.setObjVal! "expected" (toJson count)).setObjVal! "issues" (toJson issues))
  ensure (total == (← nat control "rowCount")) "epfControlScope"
  let status := if agrees then "coverageMatched" else "coverageMismatch"
  let out := (current.setObjVal! "status" (toJson status)).setObjVal! "coverage" (toJson coverage)
  return out.setObjVal! "coverageMatched" (toJson agrees)

end Payroll.Domain.ZupResume
