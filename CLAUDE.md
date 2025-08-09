# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Architecture

Tarabish is a multi-client card game implementation with:

- **Server**: Erlang/OTP application using gen_statem for game logic, Cowboy for HTTP/WebSocket
- **React Client**: Modern web client using React 15, Redux for state management
- **Python Client**: Bot implementation with manual testing capabilities
- **Dart Client**: Legacy Polymer-based client (deprecated)

The server uses a supervisor tree with `tarabish_sup` managing `table` processes, which spawn `game` processes for each active game. Game state is managed through gen_statem with states like `wait_trump` and `wait_card`.

## Development Commands

### Server (Erlang)

```bash
cd server
make                    # Compile server code
make start             # Start server (listens on port 42745)
make unit              # Run unit tests
make system            # Run system tests
make release           # Build production release
make format            # Format Erlang code
make clean             # Clean build artifacts
```

### React Client

```bash
cd client/react
npm start              # Development server with hot reload
make start             # Start with WebSocket URL configured
npm run build          # Production build
pnpm format            # Format JavaScript code
npm test               # Run tests
```

### Python Client

```bash
cd client/py
make client            # Interactive Python client
make client-msg        # Message-based client
```

## Key Files

- `server/src/game.erl`: Core game state machine and logic
- `server/src/table.erl`: Table management and player coordination
- `server/src/protocol.erl`: Client-server protocol handling
- `client/react/src/containers/App.js`: Main React application container
- `client/react/src/reducers.js`: Redux state management
- `server/rebar.config`: Erlang build configuration and dependencies

## Development Environment

The project uses Nix flakes for reproducible development environments. Run `nix develop` to get Erlang 27, rebar3, Node.js, and pnpm.

## Testing

- Server unit tests: `rebar3 eunit`
- Server system tests: `rebar3 ct --suite test/system_SUITE`
- React tests: `npm test` (jsdom environment)

The client must be built before server release as static files are served from the linked docroot.
