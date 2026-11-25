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

import au.com.integradev.delphilint.remote.SonarHostException;
import au.com.integradev.delphilint.remote.UncheckedSonarHostException;
import java.io.OutputStream;
import java.io.PrintStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import org.apache.logging.log4j.LogManager;

/** Entry point of the DelphiLint command-line interface. */
public final class DelphiLintCli {
  static final int EXIT_OK = 0;
  static final int EXIT_ISSUES = 1;
  static final int EXIT_ERROR = 2;

  /** Read by log4j2.xml for the root level; must be set before log4j initializes. */
  static final String LOG_LEVEL_PROPERTY = "delphilint.cli.logLevel";

  private DelphiLintCli() {}

  public static void main(String[] args) {
    // Before the first logger exists, so that no LoggerContext keeps the default level.
    if (Arrays.asList(args).contains("--verbose")
        && System.getProperty(LOG_LEVEL_PROPERTY) == null) {
      System.setProperty(LOG_LEVEL_PROPERTY, "info");
    }
    System.exit(run(args, System.out, System.err));
  }

  static int run(String[] args, PrintStream out, PrintStream err) {
    long start = System.nanoTime();
    CliOptions options;
    try {
      options = CliOptions.parse(args, Path.of("").toAbsolutePath());
    } catch (CliException e) {
      err.println("delphilint-cli: " + e.getMessage());
      err.println("Run with --help for usage.");
      return EXIT_ERROR;
    }
    if (options.isHelp()) {
      out.println(CliOptions.USAGE);
      return EXIT_OK;
    }
    try {
      var issues = new CliAnalysis(options).run();
      long durationMs = (System.nanoTime() - start) / 1_000_000;
      var report =
          IssueReport.of(
              issues,
              options.getBaseDir().toAbsolutePath().normalize(),
              options.getInputFiles().size(),
              durationMs);
      writeReport(report, options.getOutputFile(), out);
      err.printf(
          "delphilint-cli: %d file(s), %d issue(s), %.1f s%n",
          options.getInputFiles().size(), report.issues.size(), durationMs / 1000.0);
      return options.isFailOnIssues() && !report.issues.isEmpty() ? EXIT_ISSUES : EXIT_OK;
    } catch (CliException e) {
      err.println("delphilint-cli: " + e.getMessage());
      return EXIT_ERROR;
    } catch (SonarHostException | UncheckedSonarHostException e) {
      LogManager.getLogger(DelphiLintCli.class).debug("SonarQube error", e);
      err.println("delphilint-cli: SonarQube could not be accessed: " + e.getMessage());
      return EXIT_ERROR;
    } catch (Exception | LinkageError e) {
      // LinkageError too: a broken plugin or classpath must give exit code 2, not the JVM's 1,
      // which would read as "issues found".
      LogManager.getLogger(DelphiLintCli.class).error("Analysis failed", e);
      err.println("delphilint-cli: analysis failed: " + e);
      return EXIT_ERROR;
    }
  }

  private static void writeReport(IssueReport report, Path outputFile, PrintStream out)
      throws java.io.IOException {
    if (outputFile == null) {
      report.write(new NonClosingStream(out));
      out.println();
      out.flush();
      return;
    }
    Path parent = outputFile.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    try (OutputStream file = Files.newOutputStream(outputFile)) {
      report.write(file);
    }
  }

  /** Keeps Jackson from closing stdout after writing the report. */
  private static final class NonClosingStream extends java.io.FilterOutputStream {
    NonClosingStream(OutputStream out) {
      super(out);
    }

    @Override
    public void write(byte[] b, int off, int len) throws java.io.IOException {
      out.write(b, off, len);
    }

    @Override
    public void close() throws java.io.IOException {
      flush();
    }
  }
}
