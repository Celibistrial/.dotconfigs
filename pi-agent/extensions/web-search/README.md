# web-search

A `web_search` tool for pi, adapted from [oh-my-pi](https://github.com/can1357/oh-my-pi)'s
unified web search tool.

## Usage

The LLM calls `web_search` automatically when it needs current information. Parameters:

| Param      | Type   | Description |
|------------|--------|-------------|
| `query`    | string | Search query. Supports `"exact phrase"`, `-term`, `OR`, `site:`, `-site:`, `after:`/`before:` (YYYY-MM-DD), `inurl:`, `intitle:`, `filetype:`. |
| `recency`  | enum   | `day`, `week`, `month`, `year` |
| `limit`    | number | Max results (1–20) |
| `provider` | enum   | `auto` (default) or a provider id |

## Providers

Credentials-free (always available):

- **DuckDuckGo** — HTML endpoint with a `lite.duckduckgo.com` fallback (default)
- **Mojeek** — independent index (may be captcha-gated on some networks)

Enabled with environment variables:

| Provider | Env |
|----------|-----|
| Brave    | `BRAVE_API_KEY` |
| Tavily   | `TAVILY_API_KEY` |
| Exa      | `EXA_API_KEY` |
| Kagi     | `KAGI_API_KEY` |
| Jina     | `JINA_API_KEY` |
| SearXNG  | `SEARXNG_ENDPOINT` (+ optional `SEARXNG_TOKEN`, `SEARXNG_BASIC_USERNAME`/`SEARXNG_BASIC_PASSWORD`) |

The chain tries configured API-key providers first, then the free fallbacks. Override with:

- `PI_WEB_SEARCH_PROVIDER=brave` — force one provider
- `PI_WEB_SEARCH_ORDER=brave,tavily,duckduckgo` — custom chain order

Query constraints that would eliminate every result are relaxed and reported to the model
instead of returning nothing.
