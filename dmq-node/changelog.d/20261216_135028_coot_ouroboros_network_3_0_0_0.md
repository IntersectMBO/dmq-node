### Breaking

- `mkDiffusionConfiguration` now takes the node kernel's public peer selection
  state variable. `withNodeKernel` now requires `Hashable ntnAddr`.
- Signature ID request and acknowledgement limits moved from
  `DMQ.Policy.sigDecisionPolicy` to `DMQ.Policy.sigSubmissionConfig`.

### Non-Breaking

- Signature submission uses fast and slow peer tiers and limits each batch
  of requested signature bodies to 92,400 bytes.

### Patch

- Update to `ouroboros-network-3.0.0.0`, `cardano-diffusion-2.0.0.0` and
  `network-mux-2.0.0.0`.
- `SigSubmissionV2` rejects signature ID replies that advertise a signature
  larger than 2,800 bytes with `ProtocolErrorSigSizeTooLarge`.
- An idle `SigSubmissionV2` peer reuses its timer across wakeups with the
  same deadline. It cancels a pending timer when the deadline changes, when
  it resumes work, or when it receives `Terminate`.
