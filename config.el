;;; config.el --- Ende policy data for (config "config.el")  -*- no-byte-compile: t; -*-

(root ".")
(clear-tools)
(clear-tool-resources)
(skills t)

;; File globs cross directory boundaries. Keep source trees and skill folders shallow.
(resource project
  (include "lisp/*.el" "tests/*.el" "tests/*.py" "tests/README.org" "benchmark/*.el"
           "experiments/codex-http/*.el" "experiments/codex-http/*.py"
           "experiments/codex-http/*.rs" "experiments/codex-http/README.md"
           "experiments/codex-http/.gitignore" ".github/workflows/*.yml" ".gitignore"
           "Makefile" "Containerfile" "add-header.sh" "codex-cache.sh" "opencode-cache.sh"
           "README.org" "LICENSE" ".agents/skills/micro-refactoring/review-history.jsonl")
  (exclude "lisp/*/*" "tests/*/*" "benchmark/*/*" "experiments/codex-http/*/*"
           ".github/workflows/*/*"))
(resource skill-docs
  (include ".agents/skills/*/*.md")
  (exclude ".agents/skills/*/*/*" ".agents/skills/.*"))
(resource skill-programs
  (include ".agents/skills/*/*.el" ".agents/skills/*/*.py" ".agents/skills/*/*.sh")
  (exclude ".agents/skills/*/*/*" ".agents/skills/.*"))
(resource diagrams (include "benchmark/*.svg") (exclude "benchmark/*/*"))
(resource skill-dirs (include ".agents/skills/*") (exclude ".agents/skills/*/*" ".agents/skills/.*"))

(group inspect list_project_files read_file search_project file_info)
(group workspace run_sandbox_command refresh_sandbox merge_changes)

;; Agents share the definitions above, not Podman settings or permissions.
(podman-image "localhost/ende-dev@sha256:1c646a001698c828cccd934fc1369c650d9f93890a5dd6d62c85009e87e09c9a")
(podman-args
  "--read-only=true" "--read-only-tmpfs=true"
  "--tmpfs=/tmp:rw,exec,nosuid,nodev,mode=1777,size=1g"
  "--tmpfs=/ende-home:rw,nosuid,nodev,mode=0700,size=512m"
  "--tmpfs=/ende-runtime:rw,nosuid,nodev,mode=0700,size=64m"
  "--env=HOME=/ende-home" "--env=XDG_CONFIG_HOME=/ende-home/.config"
  "--env=XDG_CACHE_HOME=/ende-home/.cache" "--env=XDG_RUNTIME_DIR=/ende-runtime"
  "--env=TMPDIR=/tmp" "--env=LC_ALL=C.UTF-8" "--log-driver=none")

(tools project_info inspect list_history search_history read_history updated_memory
       workspace publish_changes accept_changes create_directory run_host_command spawn_agent)
(set-tool-resources inspect workspace publish_changes accept_changes
                    :resources project skill-docs skill-programs diagrams)
(set-tool-resources create_directory :resources skill-dirs)
(restrict-host-commands
  (:fixed-args "git" "rev-parse" "HEAD")
  (:fixed-args "git" "-C" "/home/peter/Documents/Programming/LLM-Projects/ende-mode"
               "--no-pager" "status" "--short" "--untracked-files=all")
  (:prefix-args "git" "-C" "/home/peter/Documents/Programming/LLM-Projects/ende-mode"
                "--no-pager" "--literal-pathspecs" "diff" "--no-ext-diff" "--no-textconv" "HEAD" "--")
  (:prefix-args "git" "-C" "/home/peter/Documents/Programming/LLM-Projects/ende-mode"
                "--literal-pathspecs" "add" "-N" "--")
  (:prefix-args "git" "-C" "/home/peter/Documents/Programming/LLM-Projects/ende-mode"
                "--literal-pathspecs" "commit" "--only" "-m" "Apply verified Ende change" "--")
  (:prefix-args "ende-activity" "sql")
  (:prefix-args "ende-activity" "data")
  (:prefix-args "ende-activity" "svg"))

(agent-config worker
  (purpose "Implement and test. In Swarm, assign parallel background workers disjoint write_paths.")
  (system-prompt "Work in your sandbox. Test and publish only assigned paths. Return changeset IDs and test results.")
  (root ".")
  (podman-image "localhost/ende-dev@sha256:1c646a001698c828cccd934fc1369c650d9f93890a5dd6d62c85009e87e09c9a")
  (podman-args
    "--read-only=true" "--read-only-tmpfs=true"
    "--tmpfs=/tmp:rw,exec,nosuid,nodev,mode=1777,size=1g"
    "--tmpfs=/ende-home:rw,nosuid,nodev,mode=0700,size=512m"
    "--tmpfs=/ende-runtime:rw,nosuid,nodev,mode=0700,size=64m"
    "--env=HOME=/ende-home" "--env=XDG_CONFIG_HOME=/ende-home/.config"
    "--env=XDG_CACHE_HOME=/ende-home/.cache" "--env=XDG_RUNTIME_DIR=/ende-runtime"
    "--env=TMPDIR=/tmp" "--env=LC_ALL=C.UTF-8" "--log-driver=none")
  (tools workspace publish_changes run_host_command)
  (set-tool-resources workspace publish_changes :resources project skill-docs skill-programs diagrams)
  (restrict-host-commands
    (:prefix-args "ende-activity" "sql")
    (:prefix-args "ende-activity" "data")
    (:prefix-args "ende-activity" "svg")))

(agent-config reviewer
  (purpose "Investigate or review privately with changeset IDs in task text. Reserve spawn_agent's changesets field for one final Swarm verification.")
  (system-prompt "For private review, start the sandbox with pwd before merge_changes and report evidence.
For a fixed candidate, run one fail-fast run_sandbox_command with all checks, including make check for code.
Report the receipt: status, version, snapshot and base.")
  (root ".")
  (podman-image "localhost/ende-dev@sha256:1c646a001698c828cccd934fc1369c650d9f93890a5dd6d62c85009e87e09c9a")
  (podman-args
    "--read-only=true" "--read-only-tmpfs=true"
    "--tmpfs=/tmp:rw,exec,nosuid,nodev,mode=1777,size=1g"
    "--tmpfs=/ende-home:rw,nosuid,nodev,mode=0700,size=512m"
    "--tmpfs=/ende-runtime:rw,nosuid,nodev,mode=0700,size=64m"
    "--env=HOME=/ende-home" "--env=XDG_CONFIG_HOME=/ende-home/.config"
    "--env=XDG_CACHE_HOME=/ende-home/.cache" "--env=XDG_RUNTIME_DIR=/ende-runtime"
    "--env=TMPDIR=/tmp" "--env=LC_ALL=C.UTF-8" "--log-driver=none")
  (tools workspace)
  (set-tool-resources workspace :resources project skill-docs skill-programs diagrams))

(agent-config skill-eval
  (purpose "Simulate one reply using only the attached skill and fixtures. Use a fresh agent per variant.")
  (skills nil))

(spawn-agent-config worker reviewer skill-eval)
