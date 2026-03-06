# FounderRep

A Stacks blockchain smart contract that tracks founder reputation through venture success rates, capital efficiency metrics, and ecosystem contribution scoring. Scores are computed on-chain from verifiable data and stored as transparent, auditable records.

---

## Features

- Founder profile registration and on-chain verification
- Venture lifecycle tracking (active, exited, acquired, failed)
- Capital efficiency scoring based on capital raised vs. returned
- Ecosystem contribution submission and verifier-attested point awards
- Mentorship relationship recording
- Peer review system with duplicate-prevention and running average scoring
- Weighted composite reputation score (0.00–100.00) recalculated on every state change
- Full score breakdown query for transparency
- Role-based verifier system managed by the contract owner

---

## Scoring Model

All scores are stored scaled by 100 (e.g., `7532` = 75.32). The composite score is a weighted sum of three components:

| Component | Weight | Description |
|---|---|---|
| Success Rate | 40% | `exited / (exited + failed)` ventures; neutral 50.00 with no history |
| Capital Efficiency | 30% | Return multiple `returned / raised`, linear up to 10x cap |
| Ecosystem | 30% | Blend of contribution points (50%) and peer review average (50%) |

New founders start at a neutral composite score of `5000` (50.00).

---

## Contract Functions

### Admin — Verifier Management

#### `add-verifier`