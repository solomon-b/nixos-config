# Default system config for fresh machines.
{ config, pkgs, lib, ... }:

{
  imports = [ ./hardware-configuration.nix ];

  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;

  services.openssh = {
    enable = true;
    passwordAuthentication = false;
    extraConfig = "PermitUserEnvironment yes";
  };

  programs.ssh.startAgent = true;

  services.sshd.enable = true;

  users = {
    mutableUsers = false;
    users.solomon = {
      isNormalUser = true;
      extraGroups = [ "wheel" "networkmanager" "keys" ];
      openssh.authorizedKeys.keys = [
        "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAqfkW5t2/b9YryHrZep/5YrsqCx+QQViXpMjepUYxQSNJ7HBJYgDOzYAv+tfNrdclmw/ESs0eEILabaB9jWPDnbj/HML/CjLOGe9qDMo94AW7SKLppyjSTyedEtoNLkCbRBTZrd22OUvn26e1nzSDltUudzHcfvHVW9NxabODwZs7BrJcANc2y13WmcyStxeMDQE/qYkJ+icsoCw6SEkBMknuJf10eSf0Xa+RFP4U3HsbxTWCpeS0AOHRD65Qd8AbPqvGWZFBxQjubznEBclWTVLtPUp7I+jbFKMsNN68hacIYewe1cdfid4jZhdbYWypZaTQ/WFOysoWnxDHpSmQQDPpzb2mElb8ZA2iA7k7jIfSAnqUAdLRgGaQ2/xuLbtxYraPQswuzJsWXuiFmiabBtquDtETcVNf/1XV3+jGZj09TpqAJ08+teBQK9svmYaqqgGEhr7qCVr6U+KNS+HcKxZrGROFLVe2IOdJnyxxQ+n+d+J9DrtEYZmSZQvBAd+ev7NTYJ+njEUD3+CoPNDU4Px0tmotQ7X70mSTO58Q6zxKTzN7BZXwfvHwLyBkwwTAhFDlq1LPWJZy/XiAgSX3t61LUxWbdAh/rK5ZA5JbCNx869W382ydPgHgDuJ/QmDogP7J4UE6gnHWgM5njWTOx8LJ1n2BOnNMIOeQlvhKLcdjp3M/jt82hAm+ZIgSDYpIlvlLmibKKBpcmndZxQjNsOJM9TMhqYD5htB9Pre/6MGaKt2MLTNFE1/ci7r0Q00GBhYpXysviiTDUxPDCUka7r6iKtZ1RMU7Ezq0he+dy0WBGSq4YEiYLX4BQYhNN+REzSlezhbRL0mNL2ukpgrF5Q40da1FIVWED+qiF8dqKEOhuHBAQOIr6T6RUy+IRJJxIm+4xc9B0uovH/3zCVn8XC6zNGhk4CyLpNs+EMT6peZqbYEXoV2yzdERS5nTvYMJ6dzsx7h5b65pS8esOE5vp4MCKsFW05J54CYnh6Eavgk8cknqOMG5d81xl+nDUCtv/dpqp+3zkOTRWNVeJ7ukME/PpOHTQTlq5p2eVbbJqFlIurbJyj0wW7ONQ9HsHbshiQ1510zCbWNKxN2dO+5h7xl6iEYMV/B5pTP9YWsovZ97UIy4OMmXvSMwasf5f76UpU69MC13XbWNj+UmiDXnb3kOjkzXbKlCI4oe0aInk1XBIXJ9PdAnFI4oIr7CNLYF9xzsZhBFTs/E7u+nsqQ3l75kcXB4KQBzyj30xFBSjoA4fI7kfImqpk8agsqPZ8u7JbybBs2YBDOmm8KSSJnd+NVRFOo7on+qEU7NBo2q464arfRps1I/IEk61esIXpzbkGeTwiMWPU0YO9CwLaDHjmDB5ZTOJmguyQpnHTWLQdkHaQBVPChMEfOkXz2LvlijYbimNI45mhVuE3a19bztysFfqszCc5rl8bbPq60aWo9APwrgQmbVIW9Mz1ph9hUcJy4JJosYPszrcZOKGAhAxAwdYBJcpJro4OOtpEgztfjYSd1iQ/EXmA+/mjxav5OtOFBQwvmoSqXKo5It0NNZWSa1CqfZvGzMzWmTYAM6XhbsXuMjFZEF3uyYTTSNdeSL5+vDy4fvfwXeAqPUAs7XYaLXwWn3k6cKjcSRKePGPD/I7MJR8mKNDXuvs9zbYm3p/mzqj5tecWn/LgYNZ3sj//73r4eUIsaOud7ljMKVWUrp7q58tbQ3pat0Id4+dmYvG4KoJ0TGriZpgqaRf8N+6pypdbGOoAIxNCHcPi1Ik1u8EGhT32OJum8fIIpFVMS/ solomon@nightshade"
        "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVA4E+d+i+e7Cmta/vOSCH77quto6rnC1OS++kzN4vworw7NMux27js0GpY82r/pJAxqCQPAsTCNpjBzDR57yiBJAmWCvFOlh+kOpQtaLUK3qPhbxjHAgh0yCa0YghDv5Im5yw9FEs446JyBpuirE0DeJkkyjXAbHgsMCiJGt/kJ7V29OvNtfqEebodCkNngCbQPuAKew8LzkISf7BL2eCEIAdJ1sD+XMfD3uavUfCiYeICmxIioBrdNJlskbh6hU2YHRURXMuamLM3UKnAbxlV0I9BXGZ+gG/pFEwgsC2ht7n61KyALs+wL+SCWGIoCXltzZOOjDpF87fg47eV4Lx5eF7PZpsvVCM+Z9mJl39YOQY6EtksY08dwqWb31EzOXA1Ouf791/V/xHlECUhQiHIDTJYr1+KWQEDuxXrkDp7RPsw/Q0lBNuAqeRScuj+cluTnXi+10PHHXNjPdu5roqgMCQRscd1v32S7Qw8OaqK3P+Bt9XDh8FqaG6lYyJisw5e0uVAQv+PHU0jYmt50M37e385Elb2cVVu4hDhVuCLKT6ulxM/mvViqFS6L68J1iAPJD/PPUD9XrIcMRoo2cIY5kQA0k6I0bMpVgQqz7lVj7ZUf293PaAba+4CBxQMPhQb6GDFYy2abRrg9w4HXm1MGrrZ2KXP60Ca/b2eACUCHeuHVJmYA79lAssw4hkeqlvsd26ANEC0rMQfN4TKnryh/YmvWP9KOiJq8oHBqUd5Pq66qHDzOWHUnkUVAjmsJXTFP4b6L6OzYuOWydnBX0z9Xd5DdkhAe2XWInuO6RR+jPX3+ZOgG5IACkEqG9a+ivnkaQOPThIhdEL7N6EdFSTPe/tNUuoDV6sif2C+FpTzMEopnBk/Y5Y9oXktdqBMme4MZvx+qkFyDei+wDc9NOCwl43UAXwI6rrVJstr8TkNKXKfc6wBEdUW9ftLoq2R36ntfxJL4om1Rrg++BcccI1AYozBphvn5vZP2ZwTsmhou7RjAmjWGw2rkze6ClJoqA6ofPKpBzEXa4RdDKbfqjSnsF5LSlCXVcF7LT4sIQIEPIse7K1RuAoxtk33MjMWX46vMSxEMV8YiTMye4Wd/9okhAh8QaaMJoKeGfTyvF6otbTRR6BLj2IBO8VSePuckSsBtwUPP/qPBl2ji7LhEU8Na7oMr45YuZRIihJ5z9mgt9cYuMMQo3doqvOoANEtRFjhn3NMbQj03jJCCD9+6MCSnBEGXieYAbqIXxG8a+VjF7MB6D5TE9qx93N/h5lfNCQy38OCzpzQ/cjh3JUYZVEeYpj69fOPjKKk464d/Usds3X6DUiIuC5zmfCboY62MZnG7OFVVOb6bSBNJr3EcY9G85GKDZ3uRYIr2ttJwiRUDF5ZUyJtyw/nMWvSX6UVAfJ+kR7LiqWIQ7EIEw4/VLuTt2MaXhrwP6ugYYYuQVe2UzchuUGWlPDOiVI0zrGJ+C8a43Q6lQ16gEU31zZlCErPtx/uSnmrFrZVnA0jNY/b5mpfgFMp3FALtg6nS1l2vbZ8FOowhDmUpJu8E6iT8giVPx/27/A3TxKmqabAQ+ZxKdh6seRQw766idjkDMeqchurFjg1SUV2zPosveS6np16/Hwcn55tqK+4P4uk1FbQT89U9pJfYL0QMt8awSOZmAY3cmSOcafCotboGVYOyeTBAOYb9snYQwsP3OUz0iFcksJwa5sL49Ub6Xy4HBUulywQuLjbRfNeJAU9nZ4HY5io2CNSkKSlrS4qbQI+A4LTSMp6mGIF7pl9P1rBevOCedJ/ solomon@lorean"
      ];
      passwordFile = "/etc/primary-user-password";
    };
    users.root.hashedPassword = "*";
  };

  nix.settings.trusted-users = [ "root" "solomon" ];
  nix.extraOptions = ''
    experimental-features = nix-command flakes
  '';

  users.users.root.openssh.authorizedKeys.keyFiles = [ /etc/ssh/authorized_keys.d/root ];

  networking = {
    hostName = "nixos";
    wireless.enable = true;
    useDHCP = lib.mkDefault true;
    # This gets replaced with a generated hostId in the install scripts
    hostId = "997f3c8d";
  };

  environment.systemPackages = [ pkgs.vim pkgs.git ];

  system.stateVersion = "22.05";
}
