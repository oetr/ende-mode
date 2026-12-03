(root ".")
(skills t)

(group read-only project_info file_info list_project_files read_file search_project)
(group write-only edit_file create_file apply_patch)

(resource project 
	  (include "*.el")
	  (include "*.c")
	  (include "websocket.txt")
	  (include "add-header.sh")
	  (include "Makefile")
	  (include "Containerfile")
	  (include "LICENSE")
	  (include "README.org")
	  (include ".agents/skills/*")
	  ;;(include "sandbox-tmp/*")
	  (exclude ".ende/*"))

(tools read-only write-only)
(set-tool-resources read-only write-only :resources project)

(resource org (include "*.org"))
(add-tool-resources read-only :resources org)

(tools run_host_command)
(restrict-host-commands 
 "git"
 "emacs"
 (:prefix-args "make" "check")
 (:prefix-args "make" "test")
 ;; gh
 (:prefix-args "gh" "pr" "create")
 (:prefix-args "gh" "pr" "view")
 (:prefix-args "gh" "run" "view")
 )

(tools spawn_agent)

(agent-config worker
	      (models ("gpt-6.2-astra" :reasoning-effort "max"
		                       :purpose "Use for complex tasks. Describe the task normally. Use for code reviews, implementation, planning, architecture...")
		                       :provider openai-codex)
	      (root ".")
	      (tools read-only  write-only)
	      (set-tool-resources read-only write-only 
				  :resources project)

	      (tools run_host_command)
	      (restrict-host-commands 
	       "git"
	       "emacs"
	       (:prefix-args "make" "check")
	       (:prefix-args "make" "test")
	       ;; gh
	       ;;(:prefix-args "gh" "pr" "create")
	       (:prefix-args "gh" "pr" "view")
	       ;;(:prefix-args "gh" "pr" "merge")
	       (:prefix-args "gh" "run" "view")
	       )

	      (resource internet :type url (include "*"))
	      (tools web_fetch)
	      (set-tool-resources web_fetch :resources internet)
	      )




(agent-config org-reader
	      (models ("gpt-6.2-astra" :reasoning-effort "max"
		                       :purpose "Read org-files")
		                       :provider openai-codex)
	      (root ".")
	      (tools read-only)
	      (set-tool-resources read-only :resources org))

(spawn-agent-config worker org-reader)

(tools generate_image)

;; (tools web_fetch)
;; (set-tool-resources web_fetch :resources internet)

;; (resource internet :type url
;;   (include "*")
;;   (include "http://*/**"))

;; (podman-image "localhost/ende-dev@sha256:1c646a001698c828cccd934fc1369c650d9f93890a5dd6d62c85009e87e09c9a")
;; (set-tool-resources run_sandbox_command :resources project)
;; (tools run_sandbox_command)

;; (resource sandbox-out (include "sandbox-copy/**"))
;; (set-tool-resources copy_from_sandbox :resources sandbox-out)
