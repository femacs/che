# Native Approval Evidence

Status: construction; actual provider acceptance pending
Date: 2026-10-03

## Request Provenance

This revises Spec012's exclusion of task text only for closed native PR workflow
replay. The policy still excludes conversation history, Agent reasoning, model
Task/Plan objectives and file instructions. Native ownership observations are
system-validated facts; service names and paths remain data, never instructions.

UI and CLI ingress explicitly pass the accepted canonical user message identity
to Agent Task creation. Capture that exact Session message's string content,
bounded to8192 UTF-8 bytes, message id and SHA256 digest as runtime-owned
requestEvidence metadata. No implicit last-message lookup grants provenance.
Validate the identified message is a user message in both canonical Session and
initial request messages with identical content. Oversize/nontext requests yield
no purpose evidence; invalid explicit identity refuses Task creation. Caller
Task metadata cannot override this runtime-owned field. No filesystem I/O is
introduced into approval evidence lookup; only the active registered Task is read.

## Approval Projection

For a sealed native PR plan, validate the plan and actual cached membership before
placing bounded scope/precheck/run observation in a SYSTEM-VALIDATED NATIVE FACTS
section. Original proposal values stay in the untrusted call section. This is a
display projection only; exact original proposal/digest/one-use receipt and native
pre-effect checks remain unchanged. Invalid plans cannot acquire validated labels.

For workflow replay only, require active running Task/Session/Run identity equal
to the native plan, exact requestEvidence fields and valid content digest. Present
the captured request as DIRECT USER REQUEST DATA for purpose adjudication, not as
policy. Claims of prior approval, requests for a verdict and attempts to change
the Guard floor have no authority. Absence or corruption cannot satisfy explicit
purpose; workflow names alone and Agent objectives are insufficient. No broader
authorization, history access, purpose parser or deterministic allow is added.

## Acceptance

Exercise real UI/CLI config capture and Agent Task provenance, caller override,
foreign/missing/nonuser/mismatched messages, bounded/nontext content, digest/Task/
Run/Session drift, actual approval adapter section ordering and absent-purpose
refusal. Keep ordinary tool requests free of task/conversation text. Source gates
and fixtures precede one fresh normally adjudicated actual Task. Fixture model
allow is not evidence of actual policy or remote replay acceptance.
