# Prison-Reform-Transparency

Prison-Reform-Transparency is a Clarity smart-contract project for monitoring prison facility conditions and tracking rehabilitation outcomes post-release.

The system consists of two independent contracts (no cross-contract calls or traits):

- condition-monitoring: Records facility registrations, periodic inspection reports, compliance scoring, and aggregated metrics to promote transparency of prison conditions.
- rehabilitation-success: Tracks participant enrollment in rehabilitation programs, session completions, final outcomes, post-release check-ins, and computed success scores.

Both contracts are designed to be simple, auditable, and to focus on the core data and workflows needed for transparency without external dependencies.

## Repository layout

- Clarinet.toml: Clarinet project configuration
- contracts/: Clarity contracts (added on the development branch)
- tests/: Project tests scaffolding
- settings/: Network settings for Clarinet
- package.json: Project metadata and scripts (Clarinet provides a base; you can add scripts as needed)

## Core concepts

### Condition Monitoring

- Facilities are uniquely identified and registered once.
- Inspections are submitted with objective metrics (e.g., sanitation, healthcare, safety) and narrative notes.
- Compliance score is computed per inspection and can be aggregated per facility.
- Public read functions surface state for external analysis.

### Rehabilitation Success

- Participants enroll in programs with distinct program IDs.
- Sessions completed, attendance, and final status are recorded.
- Post-release check-ins capture reintegration signals.
- A simple computed score summarizes success signals without external oracles.

## Development workflow

1. Main branch: project initialization files and README only.
2. Development branch: add and iterate on contracts.
3. Run clarinet check to validate contract syntax locally.
4. Open a PR from development to main with PR-DETAILS.md as the detailed description.

## Commands

- clarinet check: Validate Clarity contracts.
- clarinet contract new <name>: Scaffold a new contract in contracts/.

## Security and assumptions

- No cross-contract calls or traits are used.
- No external data sources or oracles are referenced.
- All state transitions are designed to be deterministic and verifiable on-chain.

## License

MIT
