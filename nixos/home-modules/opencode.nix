{ inputs, config, ... }:
{
  my.sops.enable = true;
  sops.secrets.aitunnel-api-key = {
    key = "aitunnel-api-key";
    sopsFile = "${inputs.secrets-folder}/llms.yaml";
  };

  programs.opencode = {
    enable = true;

    settings = {
      autoupdate = false;
      default_agent = "ask";
      model = "qwen3.7-flash";

      provider = {
        aitunnel = {
          npm = "@ai-sdk/openai-compatible";
          name = "AITUNNEL";
          options = {
            baseURL = "https://api.aitunnel.ru/v1";
            apiKey = "{file:${config.sops.secrets.aitunnel-api-key.path}}";
          };
          models = {
            "qwen3.7-flash" = {
              name = "Qwen3.7-flash";
            };
          };
        };
      };

      permission = {
        edit = "ask";
        bash = "ask";
      };
    };
  };
}
