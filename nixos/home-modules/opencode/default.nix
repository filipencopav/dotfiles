{ inputs, config, ... }:
{
  my.sops.enable = true;
  sops.secrets.aitunnel-api-key = {
    key = "aitunnel-api-key";
    sopsFile = "${inputs.secrets-folder}/llms.yaml";
  };

  programs.opencode = {
    enable = true;

    agents = {
      onboard = ./agents/onboarding.md;
    };

    skills = {
      caveman = ./skills/caveman;
    };

    settings = {
      autoupdate = false;
      default_agent = "onboard";
      model = "deepseek-v4-flash";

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
            "deepseek-v4-flash" = {
              name = "DeepSeek V4 Flash";
            };
          };
        };
      };

      permissions = [
        {
          action = "read";
          resource = "*";
          effect = "allow";
        }
        {
          action = "read";
          resource = "*.env";
          effect = "deny";
        }
        {
          action = "shell";
          resource = "*";
          effect = "ask";
        }
        {
          action = "edit";
          resource = "*";
          effect = "ask";
        }
      ];
    };
  };
}
