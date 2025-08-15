# Tarabish Game Implementation TODO

## Core Game Flow
- [x] Basic game setup with players and seating
- [x] Card dealing (6 cards per player)
- [x] Bidding phase (players bid for trump suit)
- [x] Dealing remaining cards (kitty distribution)
- [x] Playing phase (players can play cards)
- [x] Complete hand play (all 9 tricks)
- [x] Trick winner determination
- [x] Score calculation after each hand
- [x] Multiple hands until a team reaches 500 points
- [x] Game winner determination

## Game Rules Implementation
- [x] Follow suit rule enforcement
- [x] Trump playing rules (must beat highest trump if possible)
- [x] Last trick bonus (10 points)
- [ ] Bella (K+Q of trump = 20 points)
- [ ] Runs (20s and 50s)
- [x] Bait and half-bait scoring rules (partially implemented)
- [x] Team scoring (partners sit opposite each other)

## UI/UX Enhancements
- [x] Display scores for each team
- [x] Show which cards have been played in current trick
- [x] Visual indication of valid plays
- [ ] Display of runs and Bella announcements
- [x] Game status information (current phase, scores, etc.)
- [ ] End of game celebration

## Testing
- [x] Tests for trick winner determination
- [x] Tests for score calculation
- [x] Tests for follow suit enforcement
- [x] Tests for trump playing rules
- [ ] Tests for special scoring rules (Bella, runs, etc.)
- [x] Integration tests for complete game flow

## Documentation
- [x] Update QWEN.md with scoring rules
- [x] Update AGENTS.md with game flow information
- [x] Refactor LiveView templates to separate component files