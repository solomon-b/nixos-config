{ config, pkgs, ... }:

{
  services.homepage-dashboard = {
    enable = true;
    listenPort = 3000;
    allowedHosts = "*";
    environmentFile = "/etc/homepage.env";

    settings = {
      layout = {
        Organization = {
          style = "row";
          columns = 2;
        };
      };
    };

    bookmarks = [
      {
        KPBJ = [
          {
            "Mailcheap Portal" = [{
              abbr = "MP";
              href = "https://mail10.mymailcheap.com/web/login.html";
            }];
          }
        ];
      }
      {
        Work = [
          {
            Gusto = [{
              abbr = "G";
              href = "https://app.gusto.com/";
            }];
          }
          {
            Justworks = [{
              abbr = "JW";
              href = "https://secure.justworks.com/dashboard";
            }];
          }
          {
            # Bitnomial 401k
            Guideline = [{
              abbr = "GL";
              href = "https://my.guideline.com";
            }];
          }
          {
            # Co-Star 401k
            Empower-Retirement = [{
              abbr = "ER";
              href = "https://justworks.empower-retirement.com";
            }];
          }
          {
            # CJ 401k
            Fidelity = [{
              abbr = "FI";
              href = "https://digital.fidelity.com/ftgw/digital/portfolio/summary#08063";
            }];
          }
          {
            Hasura-Rippling = [{
              abbr = "RP";
              href = "https://app.rippling.com/dashboard";
            }];
          }
          {
            Mortgage-Capital-Partners = [{
              abbr = "MCP";
              href = "https://www.yourmortgageonline.com/payments";
            }];
          }
        ];
      }
      {
        Homelab = [
          {
            Tailscale = [{
              abbr = "TS";
              href = "https://login.tailscale.com/admin.home.arpas";
            }];
          }

          {
            "Digital Ocean" = [{
              abbr = "DO";
              href = "https://cloud.digitalocean.com/projects";
            }];
          }
          {
            Cloudflare = [{
              abbr = "CF";
              href = "https://dash.cloudflare.com";
            }];
          }
          {
            zigbee2mqtt = [{
              abbr = "ZB";
              href = "http://zigbee2mqtt.service.home.arpa";
            }];
          }
        ];
      }
      {
        Social = [
          {
            "Cofree Chat" = [{
              abbr = "CC";
              href = "https://riot.cofree.coffee";
            }];
          }
          {
            Reddit = [{
              abbr = "RE";
              href = "https://old.reddit.com/";
            }];
          }
          {
            "Hacker News" = [{
              abbr = "HN";
              href = "https://news.ycombinator.com";
            }];
          }
          {
            Lobsters = [{
              abbr = "L";
              href = "https://lobste.rs";
            }];
          }
          {
            YouTube = [{
              abbr = "YT";
              href = "https://youtube.com/";
            }];
          }
          {
            "Last.fm" = [{
              abbr = "FM";
              href = "https://last.fm";
            }];
          }
          {
            "Listen Brainz" = [{
              abbr = "LB";
              href = "https://listenbrainz.org/user/solomon-b";
            }];
          }
        ];
      }
    ];

    services = [
      {
        Organization = [
          {
            Paperless = {
              href = "http://paperless.service.home.arpa";
              icon = "paperless";
              widget = {
                type = "paperless";
                url = "http://paperless.service.home.arpa";
                username = "admin";
                password = "{{HOMEPAGE_FILE_PAPERLESS_PASSWORD}}";
              };
            };
          }
          {
            Planka = {
              href = "http://planka.service.home.arpa";
            };
          }
          {
            Homebox = {
              href = "http://homebox.service.home.arpa";
              icon = "homebox";
              widget = {
                type = "homebox";
                url = "http://homebox.service.home.arpa";
                username = "ssbothwell@gmail.com";
                password = "{{HOMEPAGE_FILE_HOMEBOX_PASSWORD}}";
              };
            };
          }
          {
            LubeLogger = {
              href = "http://lubelogger.service.home.arpa";
              description = "Vehicle Maintenance Tracker";
            };
          }
          {
            Home-Assistant = {
              href = "http://home-assistant.service.home.arpa";
              icon = "home-assistant";
              widget = {
                type = "homeassistant";
                url = "http://home-assistant.service.home.arpa";
                key = "{{HOMEPAGE_FILE_HOMEASSISTANT_KEY}}";
                custom = [
                  {
                    state = "sensor.envoy_202202063519_current_power_production";
                    label = "energy today";
                  }
                  {
                    state = "weather.forecast_home";
                    label = "wind speed";
                    value = "{attributes.wind_speed} {attributes.wind_speed_unit}";
                  }
                ];
              };
            };
          }
        ];
      }
      {
        Media = [
          {
            Jellyseerr = {
              href = "http://jellyseerr.service.home.arpa";
              icon = "jellyseerr";
              widget = {
                type = "jellyseerr";
                url = "http://jellyseerr.service.home.arpa";
                key = "{{HOMEPAGE_FILE_JELLYSEER_KEY}}";
              };
            };
          }
          {
            Jellyfin = {
              href = "http://jellyfin.service.home.arpa";
              icon = "jellyfin";
              widget = {
                type = "jellyfin";
                url = "http://jellyfin.service.home.arpa";
                key = "{{HOMEPAGE_FILE_JELLYFIN_KEY}}";
              };
            };
          }
          {
            navidrome = {
              href = "http://navidrome.service.home.arpa";
              icon = "navidrome";
              widget = {
                type = "navidrome";
                url = "http://navidrome.service.home.arpa";
                user = "admin";
                token = "{{HOMEPAGE_FILE_NAVIDROME_TOKEN}}";
                salt = "{{HOMEPAGE_FILE_NAVIDROME_SALT}}";
              };
            };
          }
          {
            Podgrab = {
              href = "http://podgrab.service.home.arpa";
              description = "Podcast Management";
            };
          }
          {
            immich = {
              href = "http://immich.service.home.arpa";
              icon = "immich";
              widget = {
                type = "immich";
                url = "http://immich.service.home.arpa";
                key = "{{HOMEPAGE_FILE_IMMICH_KEY}}";
                version = 2;
              };
            };
          }
          {
            TubeArchivist = {
              href = "http://tubearchivist.service.home.arpa";
              icon = "tubearchivist";
              widget = {
                type = "tubearchivist";
                url = "http://tubearchivist.service.home.arpa";
                key = "{{HOMEPAGE_FILE_TUBEARCHIVIST_KEY}}";
              };
            };
          }
        ];
      }
      {
        "File Management" = [
          {
            qBittorrent = {
              href = "http://qbittorrent.service.home.arpa";
              icon = "qbittorrent";
              widget = {
                type = "qbittorrent";
                url = "http://qbittorrent.service.home.arpa";
                username = "solomon";
                password = "{{HOMEPAGE_FILE_QBITTORRENT_PASSWORD}}";
              };
            };
          }
          {
            radarr = {
              href = "http://radarr.service.home.arpa";
              icon = "radarr";
              widget = {
                type = "radarr";
                url = "http://radarr.service.home.arpa";
                key = "{{HOMEPAGE_FILE_RADARR_KEY}}";
              };
            };
          }
          {
            sonarr = {
              href = "http://sonarr.service.home.arpa";
              icon = "sonarr";
              widget = {
                type = "sonarr";
                url = "http://sonarr.service.home.arpa";
                key = "{{HOMEPAGE_FILE_SONARR_KEY}}";
              };
            };
          }
          {
            prowlarr = {
              href = "http://prowlarr.service.home.arpa";
              icon = "prowlarr";
              widget = {
                type = "prowlarr";
                url = "http://prowlarr.service.home.arpa";
                key = "{{HOMEPAGE_FILE_PROWLARR_KEY}}";
              };
            };
          }
          {
            profilarr = {
              href = "http://profilarr.service.home.arpa";
              icon = "profilarr";
            };
          }
          {
            sabnzbd = {
              href = "http://sabnzbd.service.home.arpa";
              widget = {
                type = "sabnzbd";
                url = "http://sabnzbd.service.home.arpa";
                key = "{{HOMEPAGE_FILE_SABNZBD_KEY}}";
              };
            };
          }
          {
            bazarr = {
              href = "http://bazarr.service.home.arpa";
              icon = "bazarr";
              # widget = {
              #   type = "bazarr";
              #   url = "http://bazarr.service.home.arpa";
              #   key = "{{HOMEPAGE_FILE_BAZARR_KEY}}";
              # };
            };
          }
        ];
      }
      {
        Infrastructure = [
          {
            Grafana = {
              href = "http://grafana.service.home.arpa";
              icon = "grafana";
              description = "System statistics and graphs";
            };
          }
          {
            "Uptime Kuma" = {
              href = "http://uptime.service.home.arpa";
              icon = "uptime-kuma";
              widget = {
                type = "uptimekuma";
                url = "http://uptime.service.home.arpa";
                slug = "default";
              };
            };
          }
          {
            Forgejo = {
              href = "http://forgejo.service.home.arpa";
              icon = "forgejo";
              description = "Git mirror and Hermes issues";
              # The Forgejo API is compatible with Gitea.
              widget = {
                type = "gitea";
                url = "http://forgejo.service.home.arpa";
                key = "{{HOMEPAGE_FILE_FORGEJO_KEY}}";
              };
            };
          }
          {
            Hermes = {
              href = "http://hermes.service.home.arpa";
              description = "Homelab SRE agent";
            };
          }
          {
            # /api/v1/credits gives the account totals. It needs a management
            # key.
            OpenRouter = {
              href = "https://openrouter.ai/activity";
              description = "Account spend";
              widget = {
                type = "customapi";
                url = "https://openrouter.ai/api/v1/credits";
                headers.Authorization = "Bearer {{HOMEPAGE_FILE_OPENROUTER_KEY}}";
                refreshInterval = 300000;
                mappings = [
                  { field.data = "total_usage"; label = "Spent"; format = "float"; prefix = "$"; }
                  { field.data = "total_credits"; label = "Bought"; format = "float"; prefix = "$"; }
                ];
              };
            };
          }
          {
            "tt-rss" = {
              href = "http://tt-rss.service.home.arpa";
              icon = "tiny-tiny-rss";
              description = "Feed Reader";
            };
          }
          {
            truenas = {
              href = "http://sandra-voi.home.arpa";
              icon = "truenas";
              widget = {
                type = "truenas";
                url = "http://sandra-voi.home.arpa";
                key = "{{HOMEPAGE_FILE_TRUENAS_KEY}}";
                enablePools = true;
                # SCALE and CORE report pool sizes differently.
                nasType = "scale";
              };
            };
          }
          {
            "Enphase Solar Monitor" = {
              href = "https://enlighten.enphaseenergy.com/web";
            };
          }
        ];
      }
    ];
    widgets = [
      {
        datetime = {
          text_size = "xl";
          format = {
            dateStyle = "long";
            timeStyle = "short";
            hour12 = false;
          };
        };
      }
      {
        search = {
          provider = "duckduckgo";
          target = "_blank";
        };
      }
      {
        openmeteo = {
          label = "Los Angeles";
          latitude = 34.25193046871679;
          longitude = -118.37664240064478;
          timezone = "America/Los_Angeles";
          units = "metric"; # or imperial
          cache = 5; # Time in minutes to cache API responses, to stay within limits
        };
      }
    ];
  };

  systemd.services.homepage-dashboard = {
    serviceConfig = {
      DynamicUser = pkgs.lib.mkOverride 10 false;
    };
  };

  environment.etc."homepage.env".text = ''
    # Organization
    HOMEPAGE_FILE_PAPERLESS_PASSWORD=${config.sops.secrets.paperless-password.path}
    HOMEPAGE_FILE_HOMEBOX_PASSWORD=${config.sops.secrets.homebox-password.path}
    HOMEPAGE_FILE_HOMEASSISTANT_KEY=${config.sops.secrets.home-assistant-access-token.path}

    # Media
    HOMEPAGE_FILE_JELLYSEER_KEY=${config.sops.secrets.jellyseer-key.path}
    HOMEPAGE_FILE_JELLYFIN_KEY=${config.sops.secrets.jellyfin-key.path}
    HOMEPAGE_FILE_NAVIDROME_TOKEN=${config.sops.secrets.navidrome-token.path}
    HOMEPAGE_FILE_NAVIDROME_SALT=${config.sops.secrets.navidrome-salt.path}
    HOMEPAGE_FILE_IMMICH_KEY=${config.sops.secrets.immich-key.path}
    HOMEPAGE_FILE_TUBEARCHIVIST_KEY=${config.sops.secrets.TubeArchivist-key.path}

    # File Management
    HOMEPAGE_FILE_QBITTORRENT_PASSWORD=${config.sops.secrets.qBittorrent-password.path}
    HOMEPAGE_FILE_RADARR_KEY=${config.sops.secrets.radarr-key.path}
    HOMEPAGE_FILE_SONARR_KEY=${config.sops.secrets.sonarr-key.path}
    HOMEPAGE_FILE_PROWLARR_KEY=${config.sops.secrets.prowlarr-key.path}
    HOMEPAGE_FILE_SABNZBD_KEY=${config.sops.secrets.sabnzbd-key.path}
    # HOMEPAGE_FILE_BAZARR_KEY=${config.sops.secrets.radarr-key.path}

    # Infrastructure
    HOMEPAGE_FILE_TRUENAS_KEY=${config.sops.secrets.truenas-key.path}
    HOMEPAGE_FILE_FORGEJO_KEY=${config.sops.secrets.forgejo-homepage-key.path}
    HOMEPAGE_FILE_OPENROUTER_KEY=${config.sops.secrets.openrouter-management-key.path}
  '';

  sops.secrets = {
    paperless-password = { };
    homebox-password = { };
    home-assistant-access-token = { };

    jellyseer-key = { };
    jellyfin-key = { };
    navidrome-token = { };
    navidrome-salt = { };
    immich-key = { };
    TubeArchivist-key = { };

    qBittorrent-password = { };
    radarr-key = { };
    sonarr-key = { };
    prowlarr-key = { };
    sabnzbd-key = { };
    # bazarr-key = { };
    truenas-key = { };
    forgejo-homepage-key = { };
    openrouter-management-key = { };
  };

  services.nginx.virtualHosts."homepage.service.home.arpa" = {
    locations."/".proxyPass = "http://localhost:3000";
  };
}
