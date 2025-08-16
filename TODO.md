# Tarabish Game Implementation TODO

## Animation Preparation Tasks
- [ ] Add unique identifiers to card elements
  - Modify Card struct to include unique ID
  - Generate UUID during card creation
  - Use card ID in DOM elements for animation targeting
- [ ] Implement Phoenix streams for trick display
  - Replace current trick state with Phoenix streams
  - Add stream-based trick handling in GameServer
  - Update TrickDisplay component to use streams
- [ ] Create animation hooks infrastructure
  - Add animation hook in assets/js/hooks.js
  - Implement card movement animation logic
  - Setup LiveView event triggers for animations
- [ ] Optimize state transfers with minimal diffs
  - Replace full game_state broadcasts with targeted events
  - Add granular event types (:card_played, :trick_won, etc)
  - Implement diff-based state updates

### Card Animation System
- [ ] Implement card movement animations
  - Add CSS transitions for card movements
    ```css
    .card {
      transition: transform 0.5s ease-in-out, opacity 0.3s ease;
    }
    ```
  - Create JavaScript hook for card animations:
    ```javascript
    // assets/js/hooks.js
    const CardAnimation = {
      mounted() {
        this.handleEvent("animate-card", ({cardId, fromX, fromY, toX, toY}) => {
          const card = document.getElementById(cardId);
          // Animate from original position to target position
        })
      }
    }
    ```
  - Add animation completion handling
    ```javascript
    card.addEventListener("transitionend", () => {
      this.pushEvent("animation_complete", {cardId});
    });
    ```

### Game Event Animations
- [ ] Card play animations
  - When playing a card:
    1. Capture card's screen position
    2. Trigger animation event from LiveView
    3. Animate card to trick position
    4. Update game state after animation completes
- [ ] Trick completion animations
  - Animate all cards moving to winner's pile
  - Add visual highlight to winning player
- [ ] Special animations:
  - Bella announcement: Pulse golden border around K/Q cards
  - Runs: Sparkle effect along card sequence
  - Last trick: Highlight trick area with glowing border

### Performance Optimizations
- [ ] Implement animation queue system
  - Create prioritized animation queue
  - Add animation debouncing for rapid events
- [ ] Optimize DOM updates
  - Use `phx-update="ignore"` for animated elements
  - Implement smart re-rendering with streams
- [ ] Add animation quality settings
  - Support configurable quality levels
  - Add mobile-friendly simplified animations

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
- [ ] Tests for animation DOM stability

## Documentation
- [x] Update QWEN.md with scoring rules
- [x] Update AGENTS.md with game flow information
- [x] Refactor LiveView templates to separate component files
- [ ] Document animation architecture in QWEN.md
