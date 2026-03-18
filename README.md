No cross-contract calls. No traits. One contract handles everything.

## Core Mechanics

- Campaigns
  - Anyone can open a campaign with: funding goal (uSTX), deadline (block height), and revenue share in basis points (0–10,000).
  - Contributions are accepted until the deadline.
  - After the deadline, anyone can finalize the campaign:
    - Success: if total pledged ≥ goal, funding closes and the creator may withdraw the full pledged amount once.
    - Failure: if total pledged < goal, backers can refund their own contributions.

- Revenue Sharing
  - For successful campaigns only, the creator can deposit revenue into the contract.
  - A fixed share (bps) of each deposit becomes a backer pool.
  - Backers claim their share of the pool pro‑rata based on their contribution vs. total pledged.
  - Claims can be made anytime; unclaimed rewards remain available.

- Accounting Model
  - Each campaign accumulates a global "accumulated reward per unit" value when new revenue is deposited.
  - Each backer stores a "reward debt" snapshot. Pending rewards are computed as:
    - pending = (contribution * accPerUnit - rewardDebt) / SCALE
  - When a backer claims, rewardDebt is updated and STX is transferred from the contract to the backer.

## Data Model (simplified)

- campaigns: id => { creator, goal, deadline, bps, total-pledged, active, succeeded, pledges-withdrawn, acc-per-unit, creator-pool-balance, total-revenue-in }
- contributions: (id, backer) => { amount, reward-debt }

SCALE is a multiplier to keep integer math precise.

## Public Entry Points

- create-campaign(goal, deadline, bps) -> id
- contribute(id) with payment amount
- finalize(id)
- withdraw-pledges(id)   // creator only, once, after success
- deposit-revenue(id) with payment amount   // creator only, after success
- claim-rewards(id)
- refund(id)   // backers refund if campaign failed

Read-only helpers return campaign state, user contribution, and pending rewards.

## Constraints and Guards

- bps in [0, 10_000]
- deadline must be in the future
- contribution > 0 and only before deadline while active
- revenue deposit only after success and only by the creator
- creator can withdraw pledged funds only once
- refunds only if campaign failed

## Develop and Check

- Generate project: `clarinet new local-talent-crowdfund`
- Add a contract: `clarinet contract new talent-crowdfund`
- Edit contract in `contracts/talent-crowdfund.clar`
- Check: `clarinet check`

## Project Structure (relevant)

- Clarinet.toml
- package.json
- contracts/
  - talent-crowdfund.clar
- docs/
  - pr-description.md
  - pr-title.txt
  - commit-message.txt
- README.md
