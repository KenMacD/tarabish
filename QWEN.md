# Tarabish Project Context for Qwen Code

## Project Overview

This project is an implementation of the card game **Tarabish**, a popular game in Cape Breton. It is built using the **Elixir** programming language and the **Phoenix Framework** for the web interface. The application is designed to be a multiplayer online game where players can join a table, be dealt cards, bid for trump, and play the game through a web browser using Phoenix LiveView for real-time interaction.

### Core Technologies

*   **Elixir**: The primary programming language.
*   **Phoenix Framework**: The web framework for building the application.
*   **Phoenix LiveView**: Used for real-time, interactive user interfaces without writing JavaScript.
*   **Ecto**: A database wrapper and query generator for Elixir.
*   **SQLite**: The database (via `ecto_sqlite3`).
*   **Tailwind CSS**: Utility-first CSS framework for styling, with daisyUI for components.
*   **esbuild**: JavaScript bundler.
*   **OTP (GenServer, Registry, DynamicSupervisor)**: For managing game state, processes, and concurrency.

### Architecture

The application is structured as a standard Phoenix project:

1.  **Web Layer (`lib/tarabish_web`)**:
    *   Handles HTTP requests, routing, and LiveView interactions.
    *   Contains controllers, views, and LiveView components.
    *   The endpoint (`TarabishWeb.Endpoint`) configures the web server.
2.  **Business Logic Layer (`lib/tarabish`)**:
    *   Core game logic is encapsulated in modules like `Tarabish.CardGame`.
    *   `Tarabish.GameServer` is a `GenServer` that manages the state of a single game instance.
    *   `Tarabish.GameCreator` and `Tarabish.GameManager` (implied by `application.ex`) likely handle creating and managing multiple game processes.
    *   Uses OTP Registry and DynamicSupervisor for managing game processes.
3.  **Data Layer (`Tarabish.Repo`, potentially `Tarabish.Accounts` if users are involved)**:
    *   Uses Ecto for database interactions. SQLite is the configured database.
4.  **Frontend Assets (`assets/`)**:
    *   CSS is managed by Tailwind CSS.
    *   JavaScript is minimal, primarily for LiveView initialization (`assets/js/app.js`) and Phoenix-specific features (e.g., `phoenix_html`, `phoenix_live_view`).
    *   Vendor libraries like `topbar` are included for UI enhancements.

## Building and Running

### Prerequisites

*   Elixir 1.15+
*   Erlang/OTP
*   Node.js (for asset compilation, managed by `esbuild`)
*   Mix (Elixir's build tool)

### Setup

1.  Install dependencies: `mix deps.get`
2.  Setup the database: `mix ecto.setup` (This runs `ecto.create`, `ecto.migrate`, and `priv/repo/seeds.exs`).
3.  Setup frontend assets: `mix assets.setup` (Installs Tailwind and esbuild if missing).
4.  Build frontend assets: `mix assets.build` (Compiles CSS and JS).
    *   Alternatively, run `mix setup` which combines steps 1, 2, 3, and 4.

### Development

1.  Start the Phoenix server: `mix phx.server`
2.  Or start the server inside IEx (Interactive Elixir) for debugging: `iex -S mix phx.server`
3.  Visit `http://localhost:4000` in your browser.

### Testing

*   Run tests: `mix test`
*   Run tests with database setup: The default `test` alias runs `ecto.create --quiet`, `ecto.migrate --quiet`, and then `test`.

### Deployment

*   The project uses `mix.release` for building releases (standard Phoenix approach).
*   Assets should be deployed using `mix assets.deploy` (minifies CSS/JS and runs `phx.digest`).
*   Specific deployment guides are referenced in `README.md`.

## Development Conventions

This project adheres to standard Phoenix and Elixir development practices. Detailed guidelines are available in `AGENTS.md`, which covers Elixir, Phoenix, Ecto, HTML, and LiveView specifics, as well as project-specific rules like using `Req` for HTTP requests and multi-game support architecture.

Key points from `AGENTS.md` include:
*   **HTTP Requests**: Use the `:req` library (`Req`) for all HTTP interactions.
*   **Multi-game Support**: Implemented using `GameManager`, `GameServer` processes, `DynamicSupervisor`, and `GameRegistry`.
*   **Phoenix v1.8**: Follows specific UI guidelines, such as using `<Layouts.app>`, `<.flash_group>` only in layouts, and the `<.icon>` and `<.input>` components.
*   **Elixir Guidelines**: Avoids common pitfalls like incorrect list access, improper variable rebinding in blocks, and misuse of map access syntax on structs.
*   **Phoenix Guidelines**: Leverages router scopes correctly and avoids deprecated `Phoenix.View`.
*   **Ecto Guidelines**: Emphasizes preloading associations and correct usage of changesets.
*   **HTML/LiveView Guidelines**: Uses HEEx templates (`~H`), proper form handling with `to_form/2`, LiveView streams for collections, and specific testing practices with `LazyHTML`.

General conventions observed:
*   **Testing**: Uses ExUnit for testing. Includes `lazy_html` for testing LiveView components (test only).
*   **Formatting**: Uses the Elixir formatter (`mix format`) and Tailwind CSS formatting.
*   **Configuration**: Configuration is split into `config/config.exs` and environment-specific files (`config/dev.exs`, `config/test.exs`, `config/runtime.exs`). Secrets and runtime configuration are intended for `config/runtime.exs`.
*   **Assets**: CSS is written in `assets/css/app.css` using Tailwind directives and custom styles. JavaScript is in `assets/js/app.js`, focusing on LiveView setup.
*   **Git Hooks**: A `precommit` mix alias is defined (`mix precommit`) which runs compilation with warnings as errors, checks for unused dependencies, formats code, and runs tests. This helps enforce code quality before committing.

## Key Files and Directories

*   `README.md`: Basic setup instructions for Phoenix.
*   `mix.exs`: Project configuration, dependencies, and Mix tasks/aliases.
*   `lib/tarabish/application.ex`: OTP Application entry point, defines supervision tree.
*   `lib/tarabish/card_game.ex`: Core game state struct and pure functions for game logic (e.g., dealing, bidding).
*   `lib/tarabish/game_server.ex`: `GenServer` managing the state and lifecycle of a single game instance.
*   `lib/tarabish_web/endpoint.ex`: Phoenix Endpoint configuration.
*   `lib/tarabish_web/router.ex`: URL routing definitions.
*   `lib/tarabish_web/live/`: Directory for LiveView components (e.g., `table_live.ex` for the main game table view - file not found in exploration, but expected).
*   `assets/css/app.css`: Main CSS file, heavily Tailwind-based.
*   `assets/js/app.js`: Main JavaScript file for LiveView initialization.
*   `config/config.exs`: Main application configuration.
*   `tarabish-rules.md`: Documentation of the Tarabish card game rules this implementation is based on.

## Knowledge Gained During Development

This section documents important implementation details and patterns discovered during development that may be useful for future work:

### Game State Management

1. **Game State Structure**: The `Tarabish.CardGame` module maintains the game state with fields for:
   - `phase`: Current game phase (:waiting, :dealt, :bidding, :dealing_remaining, :playing)
   - `seats`: Map of players at each seat (north, south, east, west)
   - `deck`: Current deck of cards
   - `hands`: Map of player hands
   - `observers`: Map of observers
   - `trump_suit`: Current trump suit
   - `dealer`: Current dealer seat
   - `current_bidder`: Current bidder seat
   - `declarer`: Player who declared trump
   - `current_player`: Current player during playing phase
   - `trick`: Cards played in the current trick

2. **Dealer Rotation**: The dealer is randomly selected for the first round and should rotate clockwise for subsequent rounds.

3. **Game Phases**: The game transitions through multiple phases:
   - :waiting (players join and get ready)
   - :dealt (cards are dealt)
   - :bidding (players bid for trump suit)
   - :dealing_remaining (dealer picks up remaining cards)
   - :playing (cards are played)

### Card Playing Implementation

1. **Playing Cards**: During the :playing phase, players can play cards from their hand when it's their turn.

2. **Trick Management**: Cards played during a trick are stored in the `trick` field as a list of {seat, card} tuples.

3. **Turn Management**: The `current_player` field tracks which player's turn it is during the playing phase.

4. **Legal Plays**: The game validates that players follow suit when possible and that only the current player can play a card.

### UI Implementation

1. **Table Layout**: The game table is displayed with players positioned around the table (top, right, bottom, left).

2. **Trick Display**: During the playing phase, cards played in the current trick are displayed in a plus pattern in the center of the table.

3. **Player Hands**: Player hands are displayed at the bottom of the screen, with clickable cards for the current player during their turn.

4. **Phase Indicators**: Game phase information is displayed in the top-right corner of the screen.

### Testing

1. **Comprehensive Test Coverage**: The project includes extensive tests for all game logic, including:
   - Card dealing
   - Bidding mechanics
   - Dealer rotation
   - Card playing
   - Game phase transitions

2. **Flexible Test Assertions**: Tests are written to be flexible with random dealer selection rather than assuming specific dealer positions.

### Development Guidelines

1. **Update Documentation**: When implementing new features or discovering important implementation details, update this document (QWEN.md) and AGENTS.md to capture knowledge that may be useful for future development.

2. **Maintain Test Coverage**: Ensure all new functionality is covered by tests to maintain code quality and prevent regressions.

3. **Follow Phoenix Patterns**: Use standard Phoenix patterns for LiveView components, event handling, and state management.

4. **UI/UX Consistency**: Maintain consistent UI patterns throughout the application, following Tailwind CSS and daisyUI conventions.

When working on this project, please update this file (QWEN.md) and AGENTS.md with any new knowledge or implementation patterns you discover that would be valuable for future development work.
