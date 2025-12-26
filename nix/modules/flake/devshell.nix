{ inputs, ... }:
{
  perSystem = { config, pkgs, ... }:
    let
      discoveryToOpenApiCli = pkgs.writeShellApplication {
        name = "google-discovery-to-openapi";
        runtimeInputs = [ pkgs.nodejs ];
        text = ''
          set -euo pipefail

          src="${inputs.google-discovery-to-openapi}"
          cache_root="''${XDG_CACHE_HOME:-$HOME/.cache}/google-discovery-to-openapi"
          workdir="$cache_root/$(basename "$src")"

          if [ ! -d "$workdir" ]; then
            mkdir -p "$workdir"
            cp -R "$src"/. "$workdir"/
          fi

          cd "$workdir"
          if [ ! -d node_modules ]; then
            npm ci
          fi

          exec node ./bin/google-discovery-to-openapi.mjs "$@"
        '';
      };

      genaiGenerateOpenApi = pkgs.writeShellApplication {
        name = "genai-generate-openapi";
        runtimeInputs = [ pkgs.nodejs ];
        text = ''
          set -euo pipefail

          repo_root="$(pwd)"

          src="${inputs.google-discovery-to-openapi}"
          cache_root="''${XDG_CACHE_HOME:-$HOME/.cache}/google-discovery-to-openapi"
          workdir="$cache_root/$(basename "$src")"

          if [ ! -d "$workdir" ]; then
            mkdir -p "$workdir"
            cp -R "$src"/. "$workdir"/
          fi

          cd "$workdir"
          if [ ! -d node_modules ]; then
            npm ci
          fi

          # Convert just the Generative Language API discovery doc.
          exec node --input-type=module - "$repo_root" <<'NODE'
            import fs from 'node:fs';
            import path from 'node:path';
            import fetch from 'node-fetch';
            import * as yaml from 'js-yaml';

            import {
              generateStackQLResources,
              getCurrentDate,
              populatePaths,
              populateSecuritySchemes,
              processParameters,
              replaceSchemaRefs,
            } from './src/helper/functions.js';

            const repoRoot = process.argv[2];
            const discoveryUrl = 'https://generativelanguage.googleapis.com/$discovery/rest?version=v1beta';
            const serviceName = 'generativelanguage';
            const provider = 'googleapis.com';

            const resp = await fetch(discoveryUrl);
            if (!resp.ok) {
              throw new Error(
                'Failed to fetch discovery doc: ' + resp.status + ' ' + resp.statusText,
              );
            }
            const serviceData = await resp.json();

            const openApiDoc = {
              openapi: '3.0.3',
              info: {
                title: serviceData.title,
                description: serviceData.description,
                version: serviceData.version,
                'x-discovery-doc-revision': serviceData.revision,
                'x-generated-date': getCurrentDate(),
                contact: {
                  name: 'StackQL Studios',
                  url: 'https://github.com/stackql/google-discovery-to-openapi',
                  email: 'info@stackql.io',
                },
              },
              externalDocs: {
                url: serviceData.documentationLink,
              },
              servers: [],
              components: {},
              paths: {},
            };

            let serverUrl = serviceData.rootUrl + serviceData.servicePath;
            if (serverUrl.endsWith('/')) {
              serverUrl = serverUrl.slice(0, -1);
            }
            openApiDoc.servers = [{ url: serverUrl }];

            if (serviceData.auth) {
              openApiDoc.components.securitySchemes = populateSecuritySchemes(serviceData.auth);
            }

            openApiDoc.components.schemas = replaceSchemaRefs(serviceData.schemas);

            const sanitizeSchema = (schema) => {
              if (Array.isArray(schema)) {
                schema.forEach(sanitizeSchema);
                return;
              }
              if (!schema || typeof schema !== 'object') return;

              // The Google Discovery schema format includes keywords that are not
              // valid OpenAPI/JSON-Schema keywords. Strip them from schema objects
              // while preserving legitimate *property names* (e.g. a response field
              // named "id" under `properties`).
              if (typeof schema.id === 'string') delete schema.id;
              if (schema.type === 'any') {
                // Convert Discovery's `any` to an OpenAPI-compatible free-form object.
                schema.type = 'object';
                if (
                  schema.additionalProperties == null &&
                  schema.properties == null &&
                  schema.items == null
                ) {
                  schema.additionalProperties = {};
                }
              }
              if (schema.enumDescriptions != null) delete schema.enumDescriptions;
              if (schema.enumDeprecated != null) delete schema.enumDeprecated;

              if (schema.properties && typeof schema.properties === 'object') {
                // Avoid duplicate-field collisions in codegen when Discovery includes
                // both `_foo` and `foo` properties.
                //
                // Keeping both will often collide in generators which normalize leading
                // underscores away (Haskell does), producing duplicate record fields.
                for (const underscoredName of Object.keys(schema.properties)) {
                  if (!underscoredName.startsWith('_')) continue;
                  const plainName = underscoredName.slice(1);
                  if (!(plainName in schema.properties)) continue;

                  const underscoredSchema = schema.properties[underscoredName];
                  const plainSchema = schema.properties[plainName];

                  const plainDesc = (plainSchema && plainSchema.description) || "";
                  const underscoredDesc =
                    (underscoredSchema && underscoredSchema.description) || "";

                  const plainInternal = /internal detail/i.test(plainDesc);
                  const underscoredInternal = /internal detail/i.test(underscoredDesc);

                  // Prefer dropping the internal-detail alias.
                  const dropPlain = plainInternal && !underscoredInternal;
                  const dropUnderscored = underscoredInternal && !plainInternal;

                  if (dropPlain) {
                    delete schema.properties[plainName];
                    if (Array.isArray(schema.required)) {
                      schema.required = schema.required.filter((r) => r !== plainName);
                    }
                  } else if (dropUnderscored) {
                    delete schema.properties[underscoredName];
                    if (Array.isArray(schema.required)) {
                      schema.required = schema.required.filter((r) => r !== underscoredName);
                    }
                  } else {
                    // Default: keep the underscored property (more likely to be the
                    // real field), drop the alias.
                    delete schema.properties[plainName];
                    if (Array.isArray(schema.required)) {
                      schema.required = schema.required.filter((r) => r !== plainName);
                    }
                  }
                }

                for (const propertySchema of Object.values(schema.properties)) {
                  sanitizeSchema(propertySchema);
                }
              }

              if (schema.items) sanitizeSchema(schema.items);
              if (schema.not) sanitizeSchema(schema.not);

              for (const key of ['allOf', 'anyOf', 'oneOf', 'prefixItems']) {
                if (Array.isArray(schema[key])) sanitizeSchema(schema[key]);
              }

              if (
                schema.additionalProperties &&
                typeof schema.additionalProperties === 'object'
              ) {
                sanitizeSchema(schema.additionalProperties);
              }

              if (schema.additionalItems && typeof schema.additionalItems === 'object') {
                sanitizeSchema(schema.additionalItems);
              }

              if (schema.$defs && typeof schema.$defs === 'object') {
                for (const defSchema of Object.values(schema.$defs)) {
                  sanitizeSchema(defSchema);
                }
              }

              if (schema.definitions && typeof schema.definitions === 'object') {
                for (const defSchema of Object.values(schema.definitions)) {
                  sanitizeSchema(defSchema);
                }
              }
            };

            if (openApiDoc.components?.schemas) {
              for (const componentSchema of Object.values(openApiDoc.components.schemas)) {
                sanitizeSchema(componentSchema);
              }
            }

            let paramRefList = [];
              if (serviceData.parameters) {
                const [paramsObj, retParamsRefList] = processParameters(serviceData.parameters);
                paramRefList = retParamsRefList;
                openApiDoc.components.parameters = paramsObj;
              }

              if (openApiDoc.components?.parameters) {
                for (const param of Object.values(openApiDoc.components.parameters)) {
                  if (param && typeof param === 'object' && param.schema) {
                    sanitizeSchema(param.schema);
                  }
                }
              }

              openApiDoc.paths = populatePaths({}, serviceData.resources, paramRefList, false);

            const withStackql = generateStackQLResources(provider, openApiDoc, serviceName, false);
            const yamlText = yaml.dump(withStackql);

            fs.writeFileSync(path.join(repoRoot, 'openapi.yaml'), yamlText);
            console.error('Wrote openapi.yaml');
NODE
        '';
      };

      codegenPackages = [
        pkgs.openapi-generator-cli
        pkgs.nodejs
        pkgs.python3
        discoveryToOpenApiCli
        genaiGenerateOpenApi
      ];
    in
    {
      devShells.codegen = pkgs.mkShell {
        name = "haskell-google-genai-client-codegen";
        packages = codegenPackages;
      };

      # Full Haskell toolchain shell (haskell-flake managed).
      # This can fail to build in some nixpkgs snapshots on aarch64-darwin due to
      # ghcWithPackages issues.
      devShells.full = pkgs.mkShell {
        name = "haskell-google-genai-client-full";
        meta.description = "Haskell development environment (haskell-flake)";
        inputsFrom = [
          config.haskellProjects.default.outputs.devShell
          config.pre-commit.devShell
        ];
        packages = [
          pkgs.nixd
          pkgs.ghciwatch
          pkgs.pkg-config
          pkgs.zlib
          pkgs.zlib.dev
        ] ++ codegenPackages;
      };

      # Default shell.
      # Lightweight shell that avoids ghcWithPackages.
      devShells.default = pkgs.mkShell {
        name = "haskell-google-genai-client";
        meta.description = "Haskell development environment";
        inputsFrom = [
          config.pre-commit.devShell
        ];
        packages = [
          pkgs.nixd
          pkgs.ghciwatch
          pkgs.ghc
          pkgs.cabal-install
          pkgs.pkg-config
          pkgs.zlib
          pkgs.zlib.dev
        ] ++ codegenPackages;
      };
    };
}
