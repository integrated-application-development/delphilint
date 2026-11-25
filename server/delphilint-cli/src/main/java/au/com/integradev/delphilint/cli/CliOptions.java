/*
 * DelphiLint Server
 * Copyright (C) 2026 Integrated Application Development
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public
 * License as published by the Free Software Foundation; either
 * version 3 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <https://www.gnu.org/licenses/>.
 */
package au.com.integradev.delphilint.cli;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Parsed and validated command-line arguments of the DelphiLint CLI. */
public final class CliOptions {
  static final String DEFAULT_TOKEN_ENV = "SONAR_TOKEN";

  static final String USAGE =
      String.join(
          System.lineSeparator(),
          "Usage: delphilint-cli --base-dir DIR --bds-path DIR --compiler-version VER",
          "                      (--plugin-jar JAR | --sonar-delphi-version VER | --sonar-host-url"
              + " URL)",
          "                      [options] FILE...",
          "",
          "Analyzes Delphi source files with SonarDelphi and prints the issues as JSON.",
          "",
          "Analysis:",
          "  --base-dir DIR             Project root; all input files must lie below it.",
          "  --input-list FILE          File with input paths, one per line (in addition to"
              + " FILE...).",
          "  --bds-path DIR             RAD Studio installation, e.g."
              + " C:\\Program Files (x86)\\Embarcadero\\Studio\\37.0",
          "  --compiler-version VER     Compiler version symbol, e.g. VER370.",
          "  --properties FILE          sonar-project.properties style file (search path, defines,"
              + " ...).",
          "  -D KEY=VALUE               Extra analysis property; overrides --properties."
              + " Repeatable.",
          "",
          "Standalone mode (no SonarQube):",
          "  --plugin-jar JAR           SonarDelphi plugin jar to use as is.",
          "  --sonar-delphi-version VER SonarDelphi version to take from the plugin cache,"
              + " downloading",
          "                             it from GitHub if missing.",
          "  --disabled-rules FILE      Rule keys to disable, one per line, # starts a comment;"
              + " keys",
          "                             without a repository get 'community-delphi:'. As in the",
          "                             server, a non-empty list activates ALL rules except the",
          "                             listed ones; without it (or with an empty file) the",
          "                             SonarDelphi default rules run.",
          "",
          "Connected mode (rules, plugins and resolved issues from SonarQube):",
          "  --sonar-host-url URL       SonarQube server.",
          "  --project-key KEY          SonarQube project key.",
          "  --token-env NAME           Environment variable holding the token (default"
              + " SONAR_TOKEN).",
          "",
          "General:",
          "  --plugin-cache DIR         Plugin cache (default %APPDATA%\\DelphiLint\\plugins).",
          "  --output FILE              Write the JSON report to FILE instead of stdout.",
          "  --fail-on-issues           Exit with code 1 if there is at least one issue.",
          "  --verbose                  Log progress and SonarDelphi output to stderr.",
          "  --help                     Show this help.",
          "",
          "Exit codes: 0 success, 1 issues found (only with --fail-on-issues), 2 error.");

  private Path baseDir;
  private final List<Path> inputFiles = new ArrayList<>();
  private String bdsPath;
  private String compilerVersion;
  private Path propertiesFile;
  private final Map<String, String> extraProperties = new LinkedHashMap<>();
  private Path pluginJar;
  private String sonarDelphiVersion;
  private Path disabledRulesFile;
  private String sonarHostUrl;
  private String projectKey;
  private String tokenEnv = DEFAULT_TOKEN_ENV;
  private Path pluginCache;
  private Path outputFile;
  private boolean failOnIssues;
  private boolean verbose;
  private boolean help;

  private CliOptions() {}

  /**
   * Parses the command line. Relative paths are resolved against {@code workingDir}.
   *
   * @throws CliException if an argument is unknown, missing its value, or the combination is
   *     invalid.
   */
  public static CliOptions parse(String[] args, Path workingDir) {
    var options = new CliOptions();
    for (int i = 0; i < args.length; i++) {
      String arg = args[i];
      switch (arg) {
        case "--help":
        case "-h":
          options.help = true;
          return options;
        case "--base-dir":
          options.baseDir = workingDir.resolve(value(args, ++i, arg));
          break;
        case "--input-list":
          options.inputFiles.addAll(readInputList(workingDir.resolve(value(args, ++i, arg))));
          break;
        case "--bds-path":
          options.bdsPath = value(args, ++i, arg);
          break;
        case "--compiler-version":
          options.compilerVersion = value(args, ++i, arg);
          break;
        case "--properties":
          options.propertiesFile = workingDir.resolve(value(args, ++i, arg));
          break;
        case "-D":
          options.addProperty(value(args, ++i, arg));
          break;
        case "--plugin-jar":
          options.pluginJar = workingDir.resolve(value(args, ++i, arg));
          break;
        case "--sonar-delphi-version":
          options.sonarDelphiVersion = value(args, ++i, arg);
          break;
        case "--disabled-rules":
          options.disabledRulesFile = workingDir.resolve(value(args, ++i, arg));
          break;
        case "--sonar-host-url":
          options.sonarHostUrl = value(args, ++i, arg);
          break;
        case "--project-key":
          options.projectKey = value(args, ++i, arg);
          break;
        case "--token-env":
          options.tokenEnv = value(args, ++i, arg);
          break;
        case "--plugin-cache":
          options.pluginCache = workingDir.resolve(value(args, ++i, arg));
          break;
        case "--output":
          options.outputFile = workingDir.resolve(value(args, ++i, arg));
          break;
        case "--fail-on-issues":
          options.failOnIssues = true;
          break;
        case "--verbose":
          options.verbose = true;
          break;
        default:
          if (arg.startsWith("-D") && arg.length() > 2) {
            options.addProperty(arg.substring(2));
          } else if (arg.startsWith("-")) {
            throw new CliException("Unknown option: " + arg);
          } else {
            options.inputFiles.add(workingDir.resolve(arg));
          }
      }
    }
    options.validate();
    return options;
  }

  private static String value(String[] args, int index, String option) {
    if (index >= args.length) {
      throw new CliException("Missing value for " + option);
    }
    return args[index];
  }

  private void addProperty(String keyValue) {
    int separator = keyValue.indexOf('=');
    if (separator <= 0) {
      throw new CliException("Expected KEY=VALUE after -D, got: " + keyValue);
    }
    extraProperties.put(keyValue.substring(0, separator), keyValue.substring(separator + 1));
  }

  private static List<Path> readInputList(Path listFile) {
    try {
      List<Path> paths = new ArrayList<>();
      Path listDir = listFile.toAbsolutePath().getParent();
      for (String line : Files.readAllLines(listFile, StandardCharsets.UTF_8)) {
        String trimmed = line.strip();
        if (!trimmed.isEmpty()) {
          paths.add(listDir.resolve(trimmed));
        }
      }
      return paths;
    } catch (IOException e) {
      throw new CliException("Could not read input list " + listFile + ": " + e.getMessage(), e);
    }
  }

  private void validate() {
    if (baseDir == null) {
      throw new CliException("--base-dir is required");
    }
    if (bdsPath == null) {
      throw new CliException("--bds-path is required");
    }
    if (compilerVersion == null) {
      throw new CliException("--compiler-version is required");
    }
    if (inputFiles.isEmpty()) {
      throw new CliException("No input files given");
    }
    if (isConnected()) {
      if (projectKey == null) {
        throw new CliException("--project-key is required in connected mode");
      }
      if (disabledRulesFile != null) {
        throw new CliException(
            "--disabled-rules applies to standalone mode only; the quality profile decides in"
                + " connected mode");
      }
    } else if (pluginJar == null && sonarDelphiVersion == null) {
      throw new CliException(
          "Standalone mode needs --plugin-jar or --sonar-delphi-version (or use --sonar-host-url)");
    }
    if (pluginJar != null && sonarDelphiVersion != null) {
      throw new CliException("Use either --plugin-jar or --sonar-delphi-version, not both");
    }
  }

  public boolean isConnected() {
    return sonarHostUrl != null;
  }

  public Path getBaseDir() {
    return baseDir;
  }

  public List<Path> getInputFiles() {
    return Collections.unmodifiableList(inputFiles);
  }

  public String getBdsPath() {
    return bdsPath;
  }

  public String getCompilerVersion() {
    return compilerVersion;
  }

  public Path getPropertiesFile() {
    return propertiesFile;
  }

  public Map<String, String> getExtraProperties() {
    return Collections.unmodifiableMap(extraProperties);
  }

  public Path getPluginJar() {
    return pluginJar;
  }

  public String getSonarDelphiVersion() {
    return sonarDelphiVersion;
  }

  public Path getDisabledRulesFile() {
    return disabledRulesFile;
  }

  public String getSonarHostUrl() {
    return sonarHostUrl;
  }

  public String getProjectKey() {
    return projectKey;
  }

  public String getTokenEnv() {
    return tokenEnv;
  }

  public Path getPluginCache() {
    return pluginCache;
  }

  public Path getOutputFile() {
    return outputFile;
  }

  public boolean isFailOnIssues() {
    return failOnIssues;
  }

  public boolean isVerbose() {
    return verbose;
  }

  public boolean isHelp() {
    return help;
  }
}
