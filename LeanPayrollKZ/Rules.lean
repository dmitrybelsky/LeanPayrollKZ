import LeanPayrollKZ.EpfControls
import LeanPayrollKZ.EpfChain
import LeanPayrollKZ.ZupResume
import LeanPayrollKZ.ZupEpf
import LeanPayrollKZ.SonoBinding
import LeanPayrollKZ.Strict200
import LeanPayrollKZ.IsnaEvidence
import LeanPayrollKZ.MixedControl
import LeanPayrollKZ.ExistingBase
import LeanPayrollKZ.FilingDossier
import LeanPayrollKZ.StatementBook
import LeanPayrollKZ.ReportRelease
import LeanPayrollKZ.StatementLedger
import LeanPayrollKZ.Acceptance
import LeanPayrollKZ.Institution
import LeanPayrollKZ.Cutover
import LeanPayrollKZ.SonoFormula
import LeanPayrollKZ.Comparison
import LeanPayrollKZ.WorkflowPolicy
import LeanPayrollKZ.FilingWindow
import LeanPayrollKZ.FilingScope
import LeanPayrollKZ.FundDistribution
import LeanPayrollKZ.CorrectionPolicy
import LeanPayrollKZ.AgentScope
import LeanPayrollKZ.Integration
import LeanPayrollKZ.ExchangeRows
import LeanPayrollKZ.ReportBook
import LeanPayrollKZ.PostingDraft
import LeanPayrollKZ.PostingCheck
import LeanPayrollKZ.PayRun
import LeanPayrollKZ.PayPlan
import LeanPayrollKZ.Execution
import LeanPayrollKZ.PayDates
import LeanPayrollKZ.Registers
import LeanPayrollKZ.EvidenceRules
import LeanPayrollKZ.Reconciliation
import LeanPayrollKZ.TimeTotals
import LeanPayrollKZ.CardRules
import LeanPayrollKZ.TimecardRules
import LeanPayrollKZ.BranchRules
import LeanPayrollKZ.Recognition
import LeanPayrollKZ.ScheduleRules
import LeanPayrollKZ.ControlRules
import LeanPayrollKZ.LeaveRights
import LeanPayrollKZ.Staff
import LeanPayrollKZ.Declaration
import LeanPayrollKZ.ResidenceRules
import LeanPayrollKZ.Journal
import LeanPayrollKZ.Cashflow
import LeanPayrollKZ.Awards
import LeanPayrollKZ.Pricing
import LeanPayrollKZ.Attendance
import LeanPayrollKZ.Time
import Lean.Data.Json

namespace Payroll.Rules
open Lean

structure Request where
  mode : String
  op : String
  data : Json
  deriving FromJson, ToJson

def evaluate (calculate : Json → Json) (op : String) (j : Json) : Except String Json := do
  match op with
  | "round" =>
    let (n,d) ← fromJson? (α := Int × Nat) j
    if d == 0 then throw "zeroDenominator"
    return toJson (roundSigned n d)
  | "attendance" => Domain.attendance j
  | "price" => Domain.price j
  | "awards" => Domain.awards j
  | "cashflow" => Domain.cashflow j
  | "cashMonth" => Domain.cashMonth j
  | "sumFields" => Domain.sumFields j
  | "journalSplit" => Domain.journalSplit j
  | "trial" => Domain.trial j
  | "journalReserve" => Domain.journalReserve j
  | "journalLines" => Domain.journalLines j
  | "journalPayments" => Domain.journalPayments j
  | "presenceDays" => Domain.presenceDays j
  | "reclassify" => Domain.reclassify j
  | "annexCode" => Domain.annexCode j
  | "affectedForms" => Domain.affectedForms j
  | "formTotals" => Domain.formTotals j
  | "formAccrual" => Domain.formAccrual j
  | "formCash" => Domain.formCash j
  | "contractRate" => Domain.contractRate j
  | "service" => Staff.service j
  | "leaveRights" => Domain.leaveRights j
  | "leaveUse" => Domain.leaveUse j
  | "thresholds" => Domain.thresholds j
  | "approve" => Domain.approve j
  | "decision" => Domain.decision j
  | "deltas" => Domain.deltas j
  | "controlSpans" => Domain.controlSpans j
  | "schedulePlan" => Domain.schedulePlan j
  | "dayType" => Domain.dayType j
  | "workLimits" => Domain.workLimits j
  | "incomeLots" => Domain.incomeLots j
  | "fundSummary" => Domain.fundSummary j
  | "recognized" => Domain.recognized j
  | "unitTotals" => Domain.unitTotals j
  | "paymentControls" => Domain.paymentControls j
  | "priceLines" => Domain.priceLines j
  | "claims" => Domain.claims j
  | "withholdings" => Domain.withholdings j
  | "serviceFee" => Domain.serviceFee j
  | "timeTotals" => Domain.timeTotals j
  | "periodCheck" => Domain.periodCheck j
  | "averagePool" => Domain.averagePool j
  | "journalBasis" => Domain.journalBasis j
  | "journalCheck" => Domain.journalCheck j
  | "recoveryLimits" => Domain.recoveryLimits j
  | "taxReplay" => Domain.taxReplay j
  | "leaveMovement" => Domain.leaveMovement j
  | "leavePosting" => Domain.leavePosting j
  | "evidenceCheck" => Domain.evidenceCheck j
  | "fundLots" => Domain.fundLots j
  | "restatePayment" => Domain.restatePayment j
  | "clockMarks" => Domain.clockMarks j
  | "registerTotals" => Domain.registerTotals j
  | "migrationTotals" => Domain.migrationTotals j
  | "serviceCutoff" => do
    Domain.serviceCutoff (← j.getObjVal? "terms") (← Domain.nat j "cutoff")
    return toJson true
  | "mixedSupplement" => Domain.Mixed.supplement j
  | "mixedSummary" => Domain.Mixed.summarize j
  | "strictQuarter" => Domain.Strict200.quarter j
  | "isnaEvidence25" => Domain.IsnaEvidence.audit j
  | "zupEpf" => Domain.ZupEpf.inspectPacket j
  | "zupEpfBegin" => Domain.ZupEpf.beginBatch j
  | "zupEpfResume" => Domain.ZupResume.plan j
  | "zupEpfCoverage" => Domain.ZupResume.compare j
  | "epfChainBind" => Domain.EpfChain.bind j
  | "epfControlsTask" => Domain.EpfControls.task j
  | "epfControls" => Domain.EpfControls.collect j
  | "epfChainFinish" => Domain.EpfChain.finish j
  | "chainBalances" => Domain.EpfChain.balances j
  | "epfChainHistory" => Domain.EpfChain.history j
  | "epfChainSeries" => Domain.EpfChain.series j
  | "zupEpfStep" => Domain.ZupEpf.stepBatch j
  | "strictAnnual" => Domain.Strict200.annual j
  | "mixedControl" => Domain.Mixed.control j
  | "formLedger" => Domain.formLedger j
  | "coverage" => Domain.coverage j
  | "controlAmounts" => Domain.controlAmounts j
  | "writCap" => Domain.writCap j
  | "staffing" => Domain.staffing j
  | "leaveNet" => Domain.leaveNet j
  | "leaveSchedule" => Domain.leaveSchedule j
  | "payDeadline" => Domain.payDeadline j
  | "wageDelay" => Domain.wageDelay j
  | "payExecution" => Domain.payExecution j
  | "payPlan" => Domain.payPlan j
  | "payRun" => Domain.payRun j
  | "postingCheck" => Domain.postingCheck j
  | "costHistory" => Domain.costHistory j
  | "postingDraft" => Domain.postingDraft j
  | "costScope" => Domain.costScope j
  | "fundPostings" => Domain.fundPostings j
  | "payRetry" => Domain.payRetry j
  | "reportDelivery" => Domain.reportDelivery j
  | "reportPreflight" => Domain.reportPreflight j
  | "reportRelease" => Domain.reportRelease j
  | "reportBook" => Domain.reportBook j
  | "exchangeRows" => Domain.exchangeRows j
  | "channelEvidence" => Domain.channelEvidence j
  | "channelStatus" => Domain.channelStatus j
  | "channelRequest" => Domain.channelRequest j
  | "channelKeys" => Domain.channelKeys j
  | "channelTrial" => Domain.channelTrial j
  | "slipAudit" => Domain.slipAudit j
  | "gatewayAccess" => Domain.gatewayAccess j
  | "slipStep" => Domain.slipStep j
  | "routeCheck" => Domain.routeCheck j
  | "enbekCompare" => Domain.enbekCompare j
  | "signatureCheck" => Domain.signatureCheck j
  | "contractDecision" => Domain.contractDecision j
  | "agentBases" => Domain.agentBases j
  | "payBases" => Domain.payBases j
  | "fundProjection" => Domain.fundProjection j
  | "reversePermission" => Domain.reversePermission j
  | "ipnReconcile" => Domain.ipnReconcile j
  | "distributeFunds" => Domain.distributeFunds j
  | "correctGross" => Domain.correctGross j
  | "gphStatus" => Domain.gphStatus j
  | "filingWindow" => Domain.filingWindow j
  | "branchMovements" => Domain.branchMovements j
  | "singleControl" => Domain.singleControl j
  | "contractScope" => Domain.contractScope j
  | "leaveRoute" => Domain.leaveRoute j
  | "importDecision" => Domain.importDecision j
  | "waiverCheck" => Domain.waiverCheck j
  | "ownerVisibility" => Domain.ownerVisibility j
  | "absenceConflict" => Domain.absenceConflict j
  | "chainMatch" => Domain.chainMatch j
  | "zupMatch" => Domain.zupMatch j
  | "sonoBinding" => Domain.SonoBinding.audit j
  | "clientSummary25" => Domain.SonoBinding.clientSummary j
  | "sonoEval" => Domain.sonoEval j
  | "sonoPeriod" => Domain.sonoPeriod j
  | "dispatchPolicy" => Domain.dispatchPolicy j
  | "pendingIndexes" => Domain.pendingIndexes j
  | "bookAccess" => Domain.bookAccess j
  | "substituteSN" => Domain.substituteSN j
  | "anomalyPilot" => Domain.anomalyPilot j
  | "sectorRate" => Domain.sectorRate j
  | "tariffSheet" => Domain.tariffSheet j
  | "absenceDelivery" => Domain.absenceDelivery j
  | "personnelView" => Domain.personnelView j
  | "hrIntegrity" => Domain.hrIntegrity j
  | "inventoryCheck" => Domain.inventoryCheck j
  | "snapshotCheck" => Domain.snapshotCheck j
  | "ledgerCheck" => Domain.ledgerCheck j
  | "filingOutcome" => Domain.filingOutcome j
  | "filingDossier" => Domain.filingDossier j
  | "filingReceipt" => Domain.filingReceipt j
  | "filingBridge" => Domain.filingBridge j
  | "freezeStatement" => Domain.freezeStatement j
  | "statementBook" => Domain.statementBook j
  | "statementLedger" => Domain.statementLedger j
  | "statementCheck" => Domain.statementCheck j
  | "shiftJournal" => Domain.shiftJournal j
  | "shiftCharges" => Domain.shiftCharges j
  | "shiftAudit" => Domain.shiftAudit j
  | "deliveryCheck" => Domain.deliveryCheck j
  | "controlReview" => Domain.controlReview j
  | "signalReview" => Domain.signalReview j
  | "runReadiness" => Domain.runReadiness j
  | "existingBase" => Domain.Existing.audit calculate j
  | "taxAcceptance" => Domain.taxAcceptance calculate j
  | "benefitAcceptance" => Domain.benefitAcceptance calculate j
  | "acceptanceGate" => Domain.acceptanceGate calculate j
  | "workforce" => Domain.workforce j
  | "parallelRun" => Domain.parallelRun j
  | "trialWindow" => Domain.trialWindow j
  | "pilotPolicy" => Domain.pilotPolicy j
  | "pilotAudit" => Domain.pilotAudit j
  | _ => throw "unknownRule"

end Payroll.Rules
