
FreePay is a secure, decentralized freelancer payment escrow system built on Stacks. It protects both freelancers and clients by holding payments in escrow until work milestones are completed and approved.

## Overview

FreePay eliminates payment disputes and builds trust between freelancers and clients by:
- Holding client payments securely in blockchain escrow
- Releasing funds automatically when milestones are approved
- Providing dispute resolution mechanisms
- Creating transparent payment histories

## Key Features

### Core Protection
- **Escrow Security**: Client funds are locked in smart contracts until work is delivered
- **Milestone-Based Payments**: Projects broken into verifiable milestones with partial releases
- **Automated Releases**: Funds released automatically when milestones are approved
- **Dispute Resolution**: Independent arbitration system for resolving conflicts

### Trust & Transparency
- **On-Chain History**: Complete payment and project history stored immutably
- **Reputation Tracking**: Build verifiable track records for freelancers and clients
- **Fair Terms**: Pre-defined project terms prevent scope creep and payment disputes

## System Architecture

### Contracts
- **escrow-contract.clar**: Main payment escrow, milestone tracking, and fund management
- **dispute-arbitration.clar**: Independent dispute resolution without cross-contract calls

### Project Lifecycle
1. **Project Creation**: Client creates project with milestones and deposits total payment
2. **Milestone Tracking**: Freelancer submits work for each milestone
3. **Review & Approval**: Client reviews and approves/rejects milestone deliverables
4. **Payment Release**: Approved milestones trigger automatic fund release to freelancer
5. **Dispute Resolution**: Unresolved issues escalated to arbitration system

## Data Structures

### Project
- Client and freelancer principals
- Total project value and milestone breakdown
- Delivery deadlines and approval timeframes
- Current status and completion tracking
- Payment release history

### Milestone
- Deliverable description and requirements
- Payment amount and deadline
- Submission timestamp and content hash
- Approval status and reviewer feedback
- Dispute flags and resolution status

### Dispute
- Project and milestone references
- Dispute reason and supporting evidence
- Arbitrator assignment and decision
- Resolution timeline and outcome

## Security Features

- **Fund Safety**: Client payments locked in contract until conditions met
- **Deadline Enforcement**: Automatic actions based on time limits
- **Reputation System**: Historical performance tracking
- **Dispute Protection**: Fair arbitration for complex issues

## Getting Started

1. Install Clarinet: https://docs.hiro.so/clarinet
2. Clone this repository
3. Run `clarinet check` to validate contracts
4. Deploy to testnet for testing

## Usage Examples

### For Clients
1. Create project with milestones and deposit payment
2. Review submitted work within specified timeframes
3. Approve milestones to release payments
4. Escalate disputes if work doesn't meet requirements

### For Freelancers
1. Accept project terms and begin work
2. Submit deliverables for each milestone
3. Receive automatic payments upon approval
4. Request arbitration for unfair rejections

## Technical Notes

- All monetary values in micro-STX (1 STX = 1,000,000 micro-STX)
- Time tracking uses Stacks block heights
- No cross-contract calls or trait dependencies
- Optimized for gas efficiency and security

## Development

```bash
# Validate contracts
clarinet check

# Run interactive console
clarinet console

# Run tests
npm install && npm test
```

## Constraints & Design Decisions

- Independent contracts (no cross-contract calls per requirements)
- Minimal external dependencies for maximum security
- Clear separation of concerns between escrow and arbitration
- Simple but comprehensive dispute resolution process

---

FreePay creates a trustless environment where freelancers can work confidently knowing they'll be paid fairly, and clients can engage talent knowing their funds are protected until deliverables meet specifications.