
- No cross-contract calls or traits
- One Clarity contract: `acceldao`
- Token is an internal ledger (not SIP-010), used for governance and access
- STX treasury held by the contract, funded by member deposits

## Core Concepts

- Membership & Token
  - Deposit STX to buy governance tokens at a fixed rate
  - Internal token ledger with transfers and allowances disabled (simple governance token)
- Startups & Applications
  - Founders submit applications with requested grant amount
  - Applications can be referenced by proposals
- Governance
  - Token-weighted voting, current-balance at vote time
  - Proposals specify an application and grant amount
  - During the voting window, members vote yes/no
  - If yes > no and minimum quorum is met, anyone can execute to pay the grant from treasury
- Mentorship
  - Mentors register profiles (bio/expertise)
  - Mentors can add short notes on applications; each note increases reputation

## Repository Layout

- `contracts/acceldao.clar` — main smart contract
- `Clarinet.toml` — project configuration
- `package.json` — Clarinet tooling scripts
- `docs/` — PR artifacts

## Development

- Create contract scaffolding: `clarinet contract new acceldao`
- Lint/typecheck: Clarity checked via `clarinet check`
- Run checks: `clarinet check`

## Governance Parameters

- Min quorum (tokens): configurable variable in the contract
- Voting window (in burn blocks): set at proposal creation

## Security Notes

- No external calls; funds are only moved via explicit functions
- Token balances determine voting power at the time of voting
- Admin (deployer) can adjust rates and parameters within bounds

## Docs

- `docs/pr-title.txt` — one-line PR title
- `docs/pr-description.md` — PR description
- `docs/commit-message.txt` — one-line commit message
