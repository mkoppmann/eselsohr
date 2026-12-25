# Eselsohr

![Badge for CI workflow status](https://github.com/mkoppmann/eselsohr/actions/workflows/rewrite.yml/badge.svg)
[![OpenSSF Scorecard](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr/badge)](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr)

Eselsohr is a self-hostable bookmark manager for storing web articles.
Read them later or share access to your collection.
It’s still in an early stage of development and not ready for production.

## Build Eselsohr

Pre-built binary releases are provided as CI artifacts.

To build the project manually, you’ll need [GHC](https://en.wikipedia.org/wiki/Glasgow_Haskell_Compiler) and the [Cabal](https://www.haskell.org/cabal/) build tool.
Download this repository and change your working directory into it.
You can then install the executable with:

```shell
cabal install --install-method=copy --overwrite-policy=always
```

By default, the resulting binary gets stored in `~/.cabal/bin/eselsohr-exe`.

### Nix support

If you have [Nix installed](https://nixos.org/download.html) with [Flakes support](https://nixos.wiki/wiki/Flakes), `nix build` builds the rewrite in `v2/` with its pinned dependencies and runs its tests, and `nix run . -- --version` prints its version.
The first build takes some minutes, because Nix compiles most of the dependencies.

## Deploy Eselsohr

Eselsohr is distributed as a single binary and does not have any other dependencies.
It can be configured by using [env vars](https://en.wikipedia.org/wiki/Environment_variable) or by using a configuration file (`eselsohr --config-file /path/to/file`).
The folder with the static resources is also required.
By default it looks for an `.env` file and a `static/` directory in the current working directory.

The following values can be set:

* `DATA_FOLDER`: File path where data is getting persisted.
    Defaults to [XdgData](https://hackage.haskell.org/package/directory-1.3.6.1/docs/System-Directory.html#v:XdgData).
* `BASE_URL`: Base URL to generate HTML links.
    Defaults to `http://localhost`.
* `LOG_LEVEL`: Level for the built-in logger.
    Defaults to [Error](https://hackage.haskell.org/package/co-log-core-0.2.1.1/docs/Colog-Core-Severity.html#t:Severity).
* `PORT`: Port number on which the web server will listen.
    Defaults to `6979`.
* `LISTEN_ADDR`: Address where the web server will listen.
    Defaults to `127.0.0.1`.
* `HTTPS`: Send `HSTS` HTTP header.
    Automatically enabled when `X-Forwarded-Proto` HTTP header is set to `https`.
    Defaults to `False`.
* `DISABLE_HSTS`: Do not send `HSTS` HTTP header, when `HTTPS` is set.
    Defaults to `False`.
* `CERT_FILE`: File path to the TLS certificate file.
    Not set by default.
* `KEY_FILE`: File path to the TLS key file.
    Not set by default.
* `DEPLOYMENT_MODE`: The mode the application is running in.
    Can be `Prod`, `Test`, or `Dev`.
    Defaults to `Prod`.
* `PUBLIC_COLLECTION_CREATION`: Wether the creation of collection should be public.
    Defaults to `False`.
* `STATIC_FOLDER_PATH`: The path to the folder with static resources.
    Defaults to `static/`.

Currently, all configuration parameters are optional.
Starting Eselsohr can be as simple as executing the Eselsohr binary in a directory along with the static resources.
If you don’t allow the public creation of collections, you can generate accesstokens for collections by running `eselsohr-exe collection new`.

The `dist` directory in this repository provides deployment relevant files, like an example `rc` file for FreeBSD or a service file for systemd-based Linux distributions.

### NixOS

The flake contains a NixOS module, which runs the rewrite in `v2/` as a service.
It needs the origin under which browsers will reach it:

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    eselsohr.url = "github:mkoppmann/eselsohr/rewrite";
  };

  outputs =
    { nixpkgs, eselsohr, ... }:
    {
      nixosConfigurations.server = nixpkgs.lib.nixosSystem {
        modules = [
          ./configuration.nix
          eselsohr.nixosModules.default
          {
            services.eselsohr = {
              enable = true;
              publicOrigin = "https://bookmarks.example.org";
            };
          }
        ];
      };
    };
}
```

As root, `eselsohr-create-collection` creates a collection and prints its owner URL, which can’t be shown again.
The collections are stored in `/var/lib/eselsohr`.

Eselsohr listens on `127.0.0.1:6979` and leaves TLS to a reverse proxy, which the module doesn’t configure.
This proxy has to speak HTTP/1.1 to Eselsohr.
It must not log the paths of requests, because whoever knows the path of a page has access to it, and must not compress the pages, because their length could reveal parts of this path.
The remaining options are described in [nix/module.nix](nix/module.nix).

### Container image

For other Linux servers, the flake builds a container image with the rewrite in `v2/`.
`nix build` has to run on Linux with the same architecture, but the archive that it writes can be copied to a server without Nix.
These commands start the image with Docker:

```shell
nix build .#image
docker load --input result
docker network create eselsohr
docker run --detach --name eselsohr --restart unless-stopped --read-only --ulimit core=0 \
  --network eselsohr --publish 127.0.0.1:6979:6979 --volume eselsohr:/data \
  --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2
docker exec eselsohr eselsohr-v2 create-collection
```

The last command creates a collection and prints its owner URL, which can’t be shown again.
`docker run` can also create one, but writes this URL to the log of its container.

The reverse proxy needs the same settings as on NixOS.
To try Eselsohr without one, use `http://127.0.0.1:6979` as the origin.
Keep the address in `--publish`, because Docker otherwise opens the port to the network, even if a firewall such as ufw blocks it.
Before version 28, Docker lets neighbors in the same network reach it anyway.
The container has a Docker network of its own, because the others in the default one could read the requests.

The image isn’t in any registry, so an update, also of its C libraries, means to build and load it again, and then to replace the container.
The collections stay in the volume `eselsohr`.
To use the directory `/srv/eselsohr` instead, prepare it with `install -d -m 700 -o 65532 -g 65532 /srv/eselsohr /srv/eselsohr/collections`.

### Docker-based

Alternatively, a Docker image of the previous version is provided.
You can build and run it like so:

```shell
sudo docker build -t eselsohr .
sudo docker run -p 6979:6979 -v eselsohr-data:/data eselsohr
```

## Architecture

The app is based on the [Three Layer Cake architecture](https://www.parsonsmatt.org/2018/03/22/three_layer_haskell_cake.html).
It is similar to the [Hexagonal](https://en.wikipedia.org/wiki/Hexagonal_architecture_(software)), or [Clean](https://blog.cleancoder.com/uncle-bob/2012/08/13/the-clean-architecture.html) Architecture.
The initial code was based on the [three-layer](https://github.com/Holmusk/three-layer) project.

Eselsohr is used as a research playground for [capability-based security](https://en.wikipedia.org/wiki/Capability-based_security) in the context of web applications.

Common web applications use authentication with cookies or HTTP headers to enable identity-based authorization.
This has certain disadvantages, some of them are listed in the description of the [Waterken Server](http://waterken.sourceforge.net/web-key/).

In Eselsohr authorization works with capabilities.
A capability is a shareable, unforgeable token that references a piece of data, including the associated set of access rights.
In our case, authorized requests work with access tokens, [Base32](https://en.wikipedia.org/wiki/Base32) encoded binary data, which are transmitted either over HTTP query strings or in an HTML body.
An access token points to a `Capability`, which points to a data structure called `ObjectReference`.
They can also have some additional, optional properties like a petname, or an expiration date.
An object reference gives access to a collection or a single resource and has the associated permissions encoded within.

Object references are required for accessing the global state, like fetching an article with a specific ID.
This is enforced by authorized actions: a data type which corresponds to user actions like creating a new article, or changing an article’s title.
To obtain such an authorized action token one has to pass a object reference and in some cases the ID, on which the action will be performed, to functions which evaluate if the required permissions are set in the object reference.
This forces us to do authorization checks and we can’t forget to do them.

The application tries to incorporate the [Principle of Least Privilege](https://en.wikipedia.org/wiki/Principle_of_least_privilege) wherever it can.
Instead of using one single data storage for everything, each article collection is stored as a separate resource in the system.
In theory, if Eselsohr would have a vulnerability like a SQL Injection, an attacker could only access their own data, because they do not have a reference to the other resources.
Because access tokens are encoded binary data that point to an ID of a resource and the ID of a capability they work across multiple server instances, as long as the server has access to that resource.

Eselsohr is written in the programming language [Haskell](https://en.wikipedia.org/wiki/Haskell_(programming_language)).
Although it’s never explicitly called one, Haskell is a great language to implement capability-based techniques, as functions are pure and data has to be explicitly passed as arguments to other functions and global state is rarely used.
Side-effects in Haskell are explicit and are normally done within the IO data type.
But IO alone means that any side-effect can happen.
Eselsohr uses [type classes](https://www.haskell.org/tutorial/classes.html) in a way that [represent access to certain IO actions](https://chrispenner.ca/posts/monadio-considered-harmful).
A function that wants to e.g. scrap a website, needs to have the `MonadScraper` constraint in its signature.
All side-effects are therefore explicit and only effects that are wrapped this way can be used.
