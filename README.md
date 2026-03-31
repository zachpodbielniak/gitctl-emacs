# gitctl-emacs

Emacs Lisp port of [gitctl-nvim](https://gitlab.com/zachpodbielnial/gitctl-nvim) for Doom Emacs + Evil mode.

Manage GitHub, GitLab, Forgejo, and Gitea repositories, pull requests, issues,
releases, CI pipelines, mirrors, webhooks, SSH keys, and notifications directly
from Emacs — all backed by the `gitctl` CLI.

## Requirements

- Emacs 29+
- Doom Emacs with `evil` module (`:editor evil +everywhere`)
- [`gitctl`](https://gitlab.com/zachpodbielnial/gitctl) CLI binary in `$PATH`

## Installation

### `packages.el`

```elisp
(package! gitctl-emacs
  :recipe (:type git
           :host nil
           :repo "https://gitlab.com/zachpodbielnial/gitctl-emacs"))
```

### `config.el`

```elisp
(use-package! gitctl-emacs
  :config
  (setq gitctl-cmd "gitctl"
        gitctl-confirm-actions t)
  (map! :leader
        :desc "Git forge"  "g G" #'gitctl-repos
        :desc "Browse repos" "g B" #'gitctl-browse))
```

Run `doom sync` after adding to `packages.el`.

## Configuration

| Variable | Default | Description |
|---|---|---|
| `gitctl-cmd` | `"gitctl"` | Path or name of the gitctl binary |
| `gitctl-config` | `nil` | Config file path; nil uses default |
| `gitctl-forge` | `nil` | Force forge type: `"github"`, `"gitlab"`, `"forgejo"`, `"gitea"` |
| `gitctl-remote` | `nil` | Git remote name; nil uses `"origin"` |
| `gitctl-repo` | `nil` | Override repo as `"owner/repo"` |
| `gitctl-default-limit` | `30` | Items to fetch per list |
| `gitctl-confirm-actions` | `t` | Confirm destructive actions |
| `gitctl-title-width` | `50` | Title column width |
| `gitctl-author-width` | `16` | Author column width |

## Evil Ex Commands

| Command | Description |
|---|---|
| `:Gitctl` | Open repository list |
| `:Gitctl repos` | Repository list |
| `:Gitctl prs` | Pull request list |
| `:Gitctl issues` | Issue list |
| `:Gitctl releases` | Release list |
| `:Gitctl ci` | CI pipeline list |
| `:Gitctl notifications` | Notification list |
| `:Gitctl keys` | SSH key list |
| `:GitctlBrowse` | Repository browser/search |
| `:GitctlHelp` | Show help |

## Keybindings

### Repository List (`gitctl-repos-mode`)

| Key | Action |
|---|---|
| `RET` | Open repo detail |
| `C` | Create new repository |
| `b` | Open in browser |
| `s` / `S` | Star / unstar |
| `gr` | Refresh |
| `BS` | Go back |
| `q` | Close |

### Repository Detail (`gitctl-repo-detail-mode`)

| Key | Action |
|---|---|
| `p` | Pull requests |
| `i` | Issues |
| `r` | Releases |
| `gm` | Mirrors |
| `c` | CI pipelines |
| `gl` | Labels |
| `gk` | Commits |
| `gn` | Notifications |
| `gw` | Webhooks |
| `gK` | SSH keys |
| `gs` | Repository status |
| `ge` | Edit repository |
| `gb` | Open in browser |
| `BS` | Go back |
| `q` | Close |

### PR List (`gitctl-prs-mode`)

| Key | Action |
|---|---|
| `RET` | Open PR detail |
| `C` | Create new PR |
| `o` / `c` / `a` | Filter: open / closed / all |
| `gr` | Refresh |
| `BS` | Go back |
| `q` | Close |

### PR Detail (`gitctl-pr-detail-mode`)

| Key | Action |
|---|---|
| `m` | Merge PR |
| `c` | Close PR |
| `r` | Reopen PR |
| `b` | Open in browser |
| `BS` | Go back |
| `q` | Close |

### Issue Detail (`gitctl-issue-detail-mode`)

| Key | Action |
|---|---|
| `c` | Close issue |
| `r` | Reopen issue |
| `b` | Open in browser |
| `BS` | Go back |
| `q` | Close |

### Browse Mode (`gitctl-browse-mode`)

Fill in `Query:`, `Topic:`, `Language:` fields then `:w` to search.

### Form Mode (`gitctl-form-mode`)

Fill in fields then `:w` to submit the create/edit form.

## License

AGPLv3 — see [LICENSE](LICENSE).
