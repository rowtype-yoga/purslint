use zed_extension_api::{self as zed, Result};

struct PurslintExtension;

impl zed::Extension for PurslintExtension {
    fn new() -> Self {
        PurslintExtension
    }

    fn language_server_command(
        &mut self,
        _language_server_id: &zed::LanguageServerId,
        worktree: &zed::Worktree,
    ) -> Result<zed::Command> {
        let path = worktree
            .which("purslint-lsp")
            .unwrap_or_else(|| "purslint-lsp".to_string());
        Ok(zed::Command {
            command: path,
            args: vec![],
            env: Default::default(),
        })
    }
}

zed::register_extension!(PurslintExtension);
