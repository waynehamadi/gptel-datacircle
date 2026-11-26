# Datacircle tools for gptel

Find the best GTM APIs. We benchmark all the GTM APIs and we put the results on our website.

Our website: https://datacircle.dev

This package gives [gptel](https://github.com/karthink/gptel) four tools that call Datacircle's open API, https://api.datacircle.dev/v1, and a `datacircle` preset that adds all four. You need no key and no account.

| Tool | What the tool gives | Call |
| --- | --- | --- |
| `datacircle_list_apis` | Every GTM API on Datacircle, with the API's slug, number of plans, number of providers and best plan | `GET /apis` |
| `datacircle_best_plans` | One API's plans, sorted by score out of 100, best first. Each plan comes with a rank and a price per 1,000 calls | `GET /apis/{slug}/best` |
| `datacircle_search_plans` | Plans that match a provider or plan name, on all APIs or on one API. You can sort them by score, provider or price | `GET /plans` |
| `datacircle_provider` | The APIs a provider sells, and the provider's rank on each API | `GET /providers/{slug}` |

## Install

With Emacs 29.1 or later, install it from GitHub:

```elisp
(package-vc-install "https://github.com/waynehamadi/gptel-datacircle")
```

Then load it after gptel, in your init file:

```elisp
(with-eval-after-load 'gptel
  (require 'gptel-datacircle))
```

With use-package on Emacs 30.1 or later, this installs it and loads it after gptel:

```elisp
(use-package gptel-datacircle
  :vc (:url "https://github.com/waynehamadi/gptel-datacircle" :rev :newest)
  :after gptel)
```

It works with gptel 0.9.9.3 and later, on Emacs 29.1 and later. On Emacs 29, gptel sends tools only when Emacs was built with native JSON: `(json-available-p)` gives `t`.

## Use the tools

In a gptel buffer, start your prompt with `@datacircle` and ask a question about GTM APIs, for example:

- `@datacircle` Which email finder API is best, and what does its best plan cost per 1,000 emails?
- `@datacircle` On which APIs does Bright Data rank best?
- `@datacircle` Give me the 3 cheapest plans of the email-finder API.

The preset adds the four tools to that request. The model calls the tools it needs and answers with the plans, their scores and their prices.

You can also turn the tools on in gptel's menu: run `M-x gptel-tools` and pick the `datacircle` category. To send them with every request, add them to `gptel-tools`:

```elisp
(with-eval-after-load 'gptel-datacircle
  (setq gptel-tools (append gptel-tools gptel-datacircle-tools)))
```

## Options

```elisp
(setq gptel-datacircle-base-url "https://api.datacircle.dev/v1") ; the API's address
(setq gptel-datacircle-timeout 30) ; seconds a call may take
```

The tools only read the API, so they run without asking.

## Make each call yourself

`gptel-datacircle-call` runs a tool outside a chat. It waits for the answer and returns the JSON text the model reads:

```elisp
(gptel-datacircle-call "datacircle_best_plans" :slug "email-finder" :limit 3)
```

## What the model reads

Each tool gives the model a JSON object as text. Each plan comes with a rank, provider, plan, score, price per 1,000 (`perThousand`, in dollars) and a page on datacircle.dev. That page lists every field.

When the API gives no data, for example for an unknown slug, the tool gives `{"error": "..."}`: the API's message, and a hint to the tool that has the data. The model can then call again.

Each call runs in the background through `url-retrieve`, so Emacs never waits for the API. If the network fails, the tool gives the network's error. The API takes 60 calls a minute from one address. After a 429 answer, the call waits once, as long as the API asks, and tries again.

## Test

With gptel installed, `test/gptel-datacircle-live-test.el` runs each tool, as gptel runs it, on the live API:

```bash
emacs --batch -f package-initialize -L . -l test/gptel-datacircle-live-test.el -f ert-run-tests-batch-and-exit
```

## License

MIT. The API's data is under CC BY 4.0: https://datacircle.dev
