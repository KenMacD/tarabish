
run:
	mix phx.server

build:
	mix compile

format:
	mix format

test *ARGS:
	mix test {{ARGS}}

open-tabs:
        firefox 'http://localhost:4000/game/game-1?seat=north&name=Alice&auto_ready=true'
        firefox 'http://localhost:4000/game/game-1?seat=east&name=Bob&auto_ready=true'
        firefox 'http://localhost:4000/game/game-1?seat=south&name=Charlie&auto_ready=true'
        firefox 'http://localhost:4000/game/game-1?seat=west&name=David&auto_ready=true'

deps-outdated:
	mix "hex.outdated"

deps-update:
	mix "deps.update" --all

setup:
	@echo "Getting deps for development environment..."
	MIX_ENV=dev mix deps.get
	@echo "Creating database for development environment..."
	MIX_ENV=dev mix ecto.create
	@echo "Running migrations for development environment..."
	MIX_ENV=dev mix ecto.migrate
	@echo "Adding dialyzer..."
	MIX_ENV=dev mix dialyzer --plt

lint:
	@echo "Linting code..."
	@echo "Running Dialyzer..."
	MIX_ENV=dev mix dialyzer
	@echo "Running Credo..."
	MIX_ENV=dev mix credo
