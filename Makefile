.PHONY: all compile format test cover clean doc perf lint

all: format build-test doc

compile:
	rebar3 compile

format:
	rebar3 fmt

format_verify:
	rebar3 fmt --check

hank:
	rebar3 hank

lint:
	@output=$$(elp lint --rebar --read-config) || exit 1; \
	echo "$$output"; \
	if [ -n "$$output" ]; then \
		exit 1; \
	fi

test:
	@if command -v elixirc >/dev/null 2>&1; then \
		echo "Compiling Elixir files..."; \
		cd test && elixirc *.ex; \
	else \
		echo "Elixir not found, skipping Elixir compilation"; \
	fi
	rebar3 eunit

proper:
	rebar3 proper

cover:
	rebar3 cover

check_app_calls:
	rebar3 check_app_calls

build-test: compile xref type_check test dialyzer lint hank check_app_calls format_verify cover

clean:
	rebar3 clean

xref:
	rebar3 xref

dialyzer:
	rebar3 dialyzer

type_check:
	elp eqwalize-all --bail-on-error

doc:
	rebar3 ex_doc

release:
	@branch=$$(git rev-parse --abbrev-ref HEAD); \
	if [ "$$branch" != "main" ]; then \
		echo "Error: You must be on the main branch to release (currently on '$$branch')."; \
		exit 1; \
	fi
	@git fetch origin main --quiet
	@if [ "$$(git rev-parse HEAD)" != "$$(git rev-parse origin/main)" ]; then \
		echo "Error: Local main is not in sync with origin/main. Please pull or push first."; \
		git status -sb; \
		exit 1; \
	fi
	@if [ -n "$$(git status --porcelain)" ]; then \
		echo "Error: There are uncommitted changes. Please commit or stash them before releasing."; \
		git status --short; \
		exit 1; \
	fi
	@rebar3 hex user whoami > /dev/null 2>&1 || { \
		echo "Error: 'rebar3 hex user whoami' fails. Use rebar3 >= 3.28.0 (see mise.toml) and run 'rebar3 hex user auth'."; \
		exit 1; \
	}
	@echo "Last 5 tags:"
	@git tag --sort=-version:refname | head -n 5
	@echo ""
	@read -r -p "Enter the next tag (e.g., v1.0.0): " tag && [ -n "$$tag" ] || { echo "Tag cannot be empty. Aborted."; exit 1; }; \
	read -r -p "Did you update the README install instructions _AND_ CHANGELOG.md? (Y/N) " a && [ "$$a" = "Y" ] || { echo "Aborted."; exit 1; }; \
	git tag "$$tag" || exit 1; \
	if rebar3 compile && rebar3 hex build && rebar3 hex publish; then \
		git push origin "$$tag" && \
		gh release create "$$tag" --title "v$$tag" --notes "$$(sed -n "/## \[$$tag\]/,/## \[/p" CHANGELOG.md | sed '$$d' | tail -n +2)" && \
		echo "Released and tagged as $$tag"; \
	else \
		echo "Publish failed, removing local tag $$tag."; \
		git tag -d "$$tag"; \
		exit 1; \
	fi

perf: compile
	@echo "Running performance benchmark..."
	@erlc -o test +debug_info test/perf_benchmark.erl
	@erl -pa _build/default/lib/*/ebin test -noshell -eval "perf_benchmark:run(), halt()."
	@rm -f test/perf_benchmark.beam
