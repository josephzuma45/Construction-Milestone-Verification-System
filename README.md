# 🏗️ Construction Milestone Verification System

A Clarity smart contract that ensures fair payment for construction projects by releasing funds only after verified completion of each milestone.

## 🚀 Features

- **🔐 Escrow System**: Funds are locked in contract until milestones are verified
- **👥 Role-Based Access**: Project owners, contractors, and verifiers with specific permissions
- **📊 Milestone Tracking**: Track progress through multiple construction stages
- **⚖️ Dispute Resolution**: Built-in dispute mechanism with verifier arbitration
- **💰 Automated Payments**: Secure payment release after milestone verification

## 📋 Contract Functions

### 🏢 Project Management

#### `create-project`
Creates a new construction project with defined milestones
```clarity
(create-project contractor verifier total-amount milestone-descriptions milestone-amounts milestone-deadlines)
```

#### `get-project`
Retrieves project information
```clarity
(get-project project-id)
```

### 🎯 Milestone Operations

#### `submit-milestone`
Contractor submits completed milestone for verification
```clarity
(submit-milestone project-id milestone-id)
```

#### `verify-milestone`
Verifier approves completed milestone
```clarity
(verify-milestone project-id milestone-id)
```

#### `release-payment`
Releases payment for verified milestone
```clarity
(release-payment project-id milestone-id)
```

### ⚖️ Dispute Resolution

#### `dispute-milestone`
Raises dispute on milestone verification
```clarity
(dispute-milestone project-id milestone-id)
```

#### `resolve-dispute`
Verifier resolves milestone dispute
```clarity
(resolve-dispute project-id milestone-id approve)
```

## 🔄 Workflow

1. **Project Creation**: Owner creates project with milestones and deposits full amount
2. **Milestone Submission**: Contractor submits completed work
3. **Verification**: Independent verifier reviews and approves milestone
4. **Payment Release**: Funds automatically released to contractor
5. **Dispute Handling**: Any party can dispute, verifier arbitrates

## 📊 Project States

- **Active**: Project is ongoing
- **Completed**: All milestones paid
- **Disputed**: Has unresolved disputes

## 🏷️ Milestone States

- **Pending**: Awaiting contractor submission
- **Submitted**: Awaiting verification
- **Verified**: Approved by verifier
- **Paid**: Payment released
- **Disputed**: Under dispute
- **Rejected**: Dispute resolved against contractor

## 💻 Usage Example

```clarity
;; Create project with 3 milestones
(contract-call? .construction-milestone-verification create-project
  'SP1234...CONTRACTOR
  'SP5678...VERIFIER
  u30000000 ;; 30 STX total
  (list "Foundation" "Framing" "Roofing")
  (list u10000000 u10000000 u10000000)
  (list u100 u200 u300) ;; Block deadlines
)

;; Contractor submits milestone
(contract-call? .construction-milestone-verification submit-milestone u1 u0)

;; Verifier approves milestone
(contract-call? .construction-milestone-verification verify-milestone u1 u0)

;; Release payment
(contract-call? .construction-milestone-verification release-payment u1 u0)
```

## 🛡️ Security Features

- **Access Control**: Role-based permissions prevent unauthorized actions
- **Escrow Protection**: Funds locked until verification
- **Dispute Mechanism**: Fair resolution process
- **State Validation**: Strict state transitions prevent invalid operations

## 🧪 Testing

Run tests with Clarinet:
```bash
clarinet test
```

## 📄 License

MIT License - Build with confidence! 🚀
