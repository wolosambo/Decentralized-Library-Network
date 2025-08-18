# Libchain - Decentralized Library Network

A blockchain-based library management system that enables libraries to share catalogs, manage book lending, and create a decentralized network of interconnected library services.

## Features

- **Library Registration**: Libraries can join the decentralized network
- **Member Management**: Users register with specific libraries
- **Book Cataloging**: Libraries add books to the shared catalog
- **Borrowing System**: Members can borrow books with automatic due dates
- **Reservation System**: Reserve unavailable books for future borrowing
- **Reputation Scoring**: Member reputation based on timely returns
- **Network Fees**: Small fees for borrowing to sustain the network

## Contract Functions

### Public Functions

#### Library Management
- `register-library(name, location)` - Register a new library in the network
- `deactivate-library(library-id)` - Deactivate a library (owner/admin only)

#### Member Management
- `register-member(name, library-id)` - Join a library as a member
- `add-book(title, author, isbn, copies)` - Add books to library catalog

#### Borrowing & Returns
- `borrow-book(book-id)` - Borrow an available book
- `return-book(loan-id)` - Return a borrowed book
- `reserve-book(book-id)` - Reserve an unavailable book
- `cancel-reservation(reservation-id)` - Cancel an active reservation

#### Administrative
- `update-network-fee(new-fee)` - Update network borrowing fee (owner only)

### Read-Only Functions

- `get-book(book-id)` - Get book details
- `get-library(library-id)` - Get library information
- `get-member(member-id)` - Get member details
- `get-loan(loan-id)` - Get loan information
- `get-reservation(reservation-id)` - Get reservation details
- `get-network-stats()` - Get network statistics
- `is-book-available(book-id)` - Check book availability
- `get-member-active-loans(member-id)` - Get member's active loans count
- `calculate-late-fee(loan-id)` - Calculate late return fees

## Usage Examples

### Register a Library
```clarity
(contract-call? .Libchain register-library "Central Library" "123 Main St, City")
```

### Register as Member
```clarity
(contract-call? .Libchain register-member "John Doe" 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

### Add a Book
```clarity
(contract-call? .Libchain add-book "The Great Gatsby" "F. Scott Fitzgerald" "9780743273565" u5)
```

### Borrow a Book
```clarity
(contract-call? .Libchain borrow-book u1)
```

### Return a Book
```clarity
(contract-call? .Libchain return-book u1)
```

## Data Structures

### Books
- Title, Author, ISBN
- Library owner, total/available copies
- Creation timestamp

### Libraries
- Name, location, activity status
- Book count, member count
- Join timestamp

### Members
- Name, associated library
- Books borrowed, reputation score
- Account status and join date

### Loans
- Book ID, borrower, library
- Borrow/due dates, return status
- Active loan tracking

### Reservations
- Book ID, member, library
- Reservation and expiration dates
- Active reservation status

## Network Economics

- **Borrowing Fee**: 1 STX (1,000,000 microSTX) per borrow
- **Reputation System**: +5 points for on-time returns, -10 for late returns
- **Borrowing Limit**: Maximum 5 active loans per member
- **Loan Duration**: 144 blocks (~24 hours)
- **Reservation Duration**: 1008 blocks (~7 days)

## Development

### Prerequisites
- Clarinet CLI
- Stacks blockchain development environment

### Testing
```bash
clarinet test
```

### Deployment
```bash
clarinet deploy
```

## License

MIT License
