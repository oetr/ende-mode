;;; config.el --- Ende project policy  -*- no-byte-compile: t; -*-

;;; Shared settings

(define project-root (path "."))
(define activity "ende-activity")

(define dev-image
  "localhost/ende-dev@sha256:d01d6b2d7498ca8b66b36a78633e14bd61598448f4fc0c6c25bf43b92d3f680f")

(define sandbox-options
  (list
    ;; Filesystem
    "--read-only=true"
    "--read-only-tmpfs=true"

    ;; Temporary storage
    "--tmpfs=/tmp:rw,exec,nosuid,nodev,mode=1777,size=1g"
    "--tmpfs=/ende-home:rw,nosuid,nodev,mode=0700,size=512m"
    "--tmpfs=/ende-runtime:rw,nosuid,nodev,mode=0700,size=64m"

    ;; Environment
    "--env=HOME=/ende-home"
    "--env=XDG_CONFIG_HOME=/ende-home/.config"
    "--env=XDG_CACHE_HOME=/ende-home/.cache"
    "--env=XDG_RUNTIME_DIR=/ende-runtime"
    "--env=TMPDIR=/tmp"
    "--env=LC_ALL=C.UTF-8"

    ;; Logging
    "--log-driver=none"))


;;; Resources

(resource project
  (include "*")
  (exclude ".ende/*" "config.el" "Roadmap.org" "*.elc" "*.sqlite*"))

(define skill-file-excludes
  (list ".agents/skills/*/*/*" ".agents/skills/.*"))

(resource skill-docs
  (include ".agents/skills/*/*.md")
  (exclude skill-file-excludes))

(resource skill-programs
  (include ".agents/skills/*/*.el"
           ".agents/skills/*/*.py"
           ".agents/skills/*/*.sh")
  (exclude skill-file-excludes))

(resource diagrams
  (include "benchmark/*.svg")
  (exclude "benchmark/*/*"))

(resource skill-dirs
  (include ".agents/skills/*")
  (exclude ".agents/skills/*/*" ".agents/skills/.*"))


;;; Tool groups

(group inspect
  list_project_files read_file search_project file_info)

(group workspace
  run_sandbox_command refresh_sandbox merge_changes)


;;; Main agent

(root project-root)
(clear-tools)
(clear-tool-resources)
(skills t)

(podman-image dev-image)
(podman-args sandbox-options)

(tools project_info inspect
       list_history search_history read_history updated_memory
       workspace publish_changes accept_changes
       create_directory run_host_command spawn_agent
       query_dev_db)

(set-tool-resources inspect workspace publish_changes accept_changes
                    :resources project)

(set-tool-resources create_directory
                    :resources skill-dirs)

(restrict-host-commands
 :project-git)

(spawn-agent-config worker reviewer skill-eval)


;;; Worker

(agent-config worker
  (purpose "Implement and test. In Swarm, assign parallel background workers disjoint write_paths.")
  (system-prompt "Work in your sandbox. Test and publish only assigned paths. Return changeset IDs and test results.")

  (root project-root)
  (podman-image dev-image)
  (podman-args sandbox-options)

  (tools workspace publish_changes run_host_command)
  (set-tool-resources workspace publish_changes :resources project)

  (restrict-host-commands
    (:prefix-args activity "sql")
    (:prefix-args activity "data")
    (:prefix-args activity "svg")))


;;; Reviewer

(agent-config reviewer
  (purpose "Investigate or review privately with changeset IDs in task text. Reserve spawn_agent's changesets field for one final Swarm verification.")
  (system-prompt "For private review, start the sandbox with pwd before merge_changes and report evidence.
For a fixed candidate, run one fail-fast run_sandbox_command with all checks, including make check for code.
Report the receipt: status, version, snapshot and base.")

  (root project-root)
  (podman-image dev-image)
  (podman-args sandbox-options)

  (tools workspace)
  (set-tool-resources workspace :resources project))


;;; Skill evaluator

(agent-config skill-eval
  (purpose "Simulate one reply using only the attached skill and fixtures. Use a fresh agent per variant.")
  (skills nil))
