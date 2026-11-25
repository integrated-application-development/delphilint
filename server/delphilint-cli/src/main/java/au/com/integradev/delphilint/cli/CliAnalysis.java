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

import au.com.integradev.delphilint.analysis.AnalysisOrchestrator;
import au.com.integradev.delphilint.analysis.DelphiIssue;
import au.com.integradev.delphilint.analysis.EngineStartupConfiguration;
import au.com.integradev.delphilint.maintenance.FallbackPluginProvider;
import au.com.integradev.delphilint.maintenance.SonarDelphiDownloader;
import au.com.integradev.delphilint.remote.SonarHost;
import au.com.integradev.delphilint.remote.SonarHostException;
import au.com.integradev.delphilint.remote.sonarqube.HttpSonarApi;
import au.com.integradev.delphilint.remote.sonarqube.SonarQubeHost;
import au.com.integradev.delphilint.remote.sonarqube.Version;
import au.com.integradev.delphilint.remote.standalone.ConfigurableStandaloneSonarHost;
import au.com.integradev.delphilint.remote.standalone.DefaultStandaloneSonarHost;
import au.com.integradev.delphilint.server.SonarProjectProperties;
import au.com.integradev.delphilint.server.plugin.CachingPluginDownloader;
import au.com.integradev.delphilint.server.plugin.DownloadedPlugin;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.sonarsource.sonarlint.core.commons.Language;
import org.sonarsource.sonarlint.core.commons.log.ClientLogOutput;
import org.sonarsource.sonarlint.core.commons.log.SonarLintLogger;

/**
 * Runs one analysis in-process: resolves the SonarDelphi plugin(s), starts the analysis engine,
 * analyzes the input files and stops the engine again. Mirrors what the server does for an
 * INITIALIZE followed by one ANALYZE request, without the TCP layer.
 */
final class CliAnalysis {
  private static final Logger LOG = LogManager.getLogger(CliAnalysis.class);

  private final CliOptions options;

  CliAnalysis(CliOptions options) {
    this.options = options;
  }

  /** The issues found, with file paths relative to the base directory. */
  Set<DelphiIssue> run() throws SonarHostException, IOException {
    Path baseDir = options.getBaseDir().toAbsolutePath().normalize();
    if (!Files.isDirectory(baseDir)) {
      throw new CliException("Base directory not found: " + baseDir);
    }
    if (!Files.isDirectory(Path.of(options.getBdsPath()))) {
      throw new CliException("RAD Studio installation not found: " + options.getBdsPath());
    }
    Set<Path> inputFiles = resolveInputFiles(baseDir);
    Map<String, String> properties = readProperties();

    // Read the token only in connected mode, keep it in this method, and never log it.
    String token = options.isConnected() ? readToken() : "";
    SonarHost remoteHost =
        options.isConnected()
            ? new SonarQubeHost(
                new HttpSonarApi(options.getSonarHostUrl(), token),
                options.getProjectKey(),
                Language.DELPHI.getLanguageKey(),
                Language.DELPHI.getPluginKey(),
                Language.DELPHI.getLanguageKey())
            : null;

    Set<Path> pluginPaths = resolvePlugins(remoteHost);
    LOG.info("Starting analysis engine with plugins {}", pluginPaths);
    var startupConfig =
        new EngineStartupConfiguration(
            options.getBdsPath(), options.getCompilerVersion(), pluginPaths);

    var logOutput = new CliLogOutput();
    SonarLintLogger.setTarget(logOutput);
    try (var orchestrator = new AnalysisOrchestrator(startupConfig)) {
      // The engine only logs a plugin that fails to load and then runs without rules; a quality
      // gate must not read that as "no issues".
      String pluginKey = Language.DELPHI.getPluginKey();
      if (!orchestrator.getLoadedPlugins().getPluginInstancesByKeys().containsKey(pluginKey)) {
        throw new CliException(
            "The SonarDelphi plugin ("
                + pluginKey
                + ") could not be loaded from "
                + pluginPaths
                + "; run with --verbose for the cause");
      }
      SonarHost host = remoteHost != null ? remoteHost : standaloneHost(orchestrator);
      LOG.info("Analyzing {} files with host {}", inputFiles.size(), host.getName());
      return orchestrator.runAnalysis(baseDir, inputFiles, null, host, properties);
    } finally {
      SonarLintLogger.setTarget(null);
    }
  }

  private Set<Path> resolveInputFiles(Path baseDir) {
    Set<Path> files = new LinkedHashSet<>();
    for (Path file : options.getInputFiles()) {
      Path absolute = file.toAbsolutePath().normalize();
      if (!absolute.startsWith(baseDir)) {
        throw new CliException("Input file is not below the base directory: " + absolute);
      }
      if (!Files.isRegularFile(absolute)) {
        throw new CliException("Input file not found: " + absolute);
      }
      files.add(absolute);
    }
    return files;
  }

  private Map<String, String> readProperties() {
    Map<String, String> properties = new HashMap<>();
    Path propertiesFile = options.getPropertiesFile();
    if (propertiesFile != null) {
      if (!Files.isRegularFile(propertiesFile)) {
        throw new CliException("Properties file not found: " + propertiesFile);
      }
      properties.putAll(new SonarProjectProperties(propertiesFile).toMap());
    }
    properties.putAll(options.getExtraProperties());
    return properties;
  }

  private String readToken() {
    String token = System.getenv(options.getTokenEnv());
    if (token == null || token.isBlank()) {
      throw new CliException(
          "Connected mode needs a SonarQube token in the environment variable "
              + options.getTokenEnv());
    }
    return token;
  }

  private Set<Path> resolvePlugins(SonarHost remoteHost) throws SonarHostException, IOException {
    if (remoteHost != null) {
      Path cache = pluginCache();
      var downloaded = new CachingPluginDownloader(cache).getRemotePluginJars(remoteHost);
      if (downloaded.isPresent()) {
        return downloaded.get().stream().map(DownloadedPlugin::getPath).collect(Collectors.toSet());
      }
      LOG.warn("The SonarQube host offers no SonarDelphi plugin; using the standalone plugin");
      if (options.getPluginJar() == null && options.getSonarDelphiVersion() == null) {
        throw new CliException(
            "The SonarQube host offers no SonarDelphi plugin; pass --plugin-jar or"
                + " --sonar-delphi-version as a fallback");
      }
    }
    if (options.getPluginJar() != null) {
      if (!Files.isRegularFile(options.getPluginJar())) {
        throw new CliException("Plugin jar not found: " + options.getPluginJar());
      }
      return Set.of(options.getPluginJar().toAbsolutePath());
    }
    Version version;
    try {
      version = new Version(options.getSonarDelphiVersion());
    } catch (NumberFormatException e) {
      throw new CliException("Invalid SonarDelphi version: " + options.getSonarDelphiVersion(), e);
    }
    var provider = new FallbackPluginProvider(pluginCache(), new SonarDelphiDownloader());
    return Set.of(provider.getPlugin(version).getPath());
  }

  private Path pluginCache() throws IOException {
    Path cache = options.getPluginCache();
    if (cache == null) {
      String appData = System.getenv("APPDATA");
      if (appData == null) {
        throw new CliException("APPDATA is not set; pass --plugin-cache");
      }
      cache = Path.of(appData, "DelphiLint", "plugins");
    }
    Files.createDirectories(cache);
    return cache;
  }

  private SonarHost standaloneHost(AnalysisOrchestrator orchestrator) {
    Path rulesFile = options.getDisabledRulesFile();
    Set<String> disabled = rulesFile == null ? Set.of() : DisabledRules.read(rulesFile);
    if (disabled.isEmpty()) {
      // Same as the server: no disabled rules means the SonarDelphi default profile.
      return new DefaultStandaloneSonarHost(orchestrator.getLoadedPlugins());
    }
    // Same as the server: with disabled rules, all rules except the listed ones are active.
    return new ConfigurableStandaloneSonarHost(orchestrator.getLoadedPlugins(), disabled);
  }

  /**
   * Forwards SonarDelphi's own log output to log4j (stderr). Only errors show by default;
   * SonarDelphi's warnings (e.g. unresolved symbols in the analyzed code) are about the code, not
   * the run, and show with --verbose.
   */
  private static final class CliLogOutput implements ClientLogOutput {
    private static final Logger SONAR_LOG = LogManager.getLogger("SonarDelphi");

    @Override
    public void log(String message, Level level) {
      if (level == Level.ERROR) {
        SONAR_LOG.error(message);
      } else if (level == Level.WARN) {
        SONAR_LOG.info(message);
      } else {
        SONAR_LOG.debug(message);
      }
    }
  }
}
