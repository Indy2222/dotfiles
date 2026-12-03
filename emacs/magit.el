(use-package magit
  :straight t
  :ensure t)

(setenv "SSH_AUTH_SOCK"
        (concat (getenv "XDG_RUNTIME_DIR")
                "/ssh-agent.socket"))
