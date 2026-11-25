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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

class CliOptionsTest {
  private static final Path WORK = Path.of("work").toAbsolutePath();

  private static String[] standalone(String... extra) {
    String[] base = {
      "--base-dir",
      "proj",
      "--bds-path",
      "bds",
      "--compiler-version",
      "VER370",
      "--plugin-jar",
      "p.jar"
    };
    String[] all = new String[base.length + extra.length];
    System.arraycopy(base, 0, all, 0, base.length);
    System.arraycopy(extra, 0, all, base.length, extra.length);
    return all;
  }

  @Test
  void parsesStandaloneArguments() {
    var options =
        CliOptions.parse(
            standalone("-D", "a=1", "-Db=x=y", "--fail-on-issues", "src/A.pas", "B.pas"), WORK);

    assertEquals(WORK.resolve("proj"), options.getBaseDir());
    assertEquals(
        List.of(WORK.resolve("src/A.pas"), WORK.resolve("B.pas")), options.getInputFiles());
    assertEquals(Map.of("a", "1", "b", "x=y"), options.getExtraProperties());
    assertEquals(WORK.resolve("p.jar"), options.getPluginJar());
    assertTrue(options.isFailOnIssues());
    assertFalse(options.isConnected());
  }

  @Test
  void connectedModeNeedsProjectKey() {
    String[] args = {
      "--base-dir",
      "p",
      "--bds-path",
      "b",
      "--compiler-version",
      "VER370",
      "--sonar-host-url",
      "https://sonar.example",
      "A.pas"
    };
    var e = assertThrows(CliException.class, () -> CliOptions.parse(args, WORK));
    assertTrue(e.getMessage().contains("--project-key"));
  }

  @Test
  void standaloneNeedsPluginSource() {
    String[] args = {"--base-dir", "p", "--bds-path", "b", "--compiler-version", "VER370", "A.pas"};
    assertThrows(CliException.class, () -> CliOptions.parse(args, WORK));
  }

  @Test
  void rejectsUnknownOptionAndMissingValue() {
    assertThrows(CliException.class, () -> CliOptions.parse(standalone("--nope", "A.pas"), WORK));
    assertThrows(CliException.class, () -> CliOptions.parse(standalone("A.pas", "--output"), WORK));
    assertThrows(
        CliException.class, () -> CliOptions.parse(standalone("-D", "novalue", "A"), WORK));
  }

  @Test
  void readsInputListRelativeToItsFolder(@TempDir Path dir) throws IOException {
    Path list = dir.resolve("files.txt");
    Files.writeString(list, "A.pas\n\n  sub/B.pas  \n", StandardCharsets.UTF_8);

    var options = CliOptions.parse(standalone("--input-list", list.toString()), WORK);

    assertEquals(List.of(dir.resolve("A.pas"), dir.resolve("sub/B.pas")), options.getInputFiles());
  }

  @Test
  void badArgumentsGiveExitCodeTwo() {
    var err = new ByteArrayOutputStream();
    int code =
        DelphiLintCli.run(
            new String[] {"--bogus"},
            new PrintStream(new ByteArrayOutputStream()),
            new PrintStream(err));
    assertEquals(DelphiLintCli.EXIT_ERROR, code);
    assertTrue(err.toString().contains("Unknown option"));
  }

  @Test
  void helpGivesExitCodeZero() {
    var out = new ByteArrayOutputStream();
    int code =
        DelphiLintCli.run(
            new String[] {"--help"},
            new PrintStream(out),
            new PrintStream(new ByteArrayOutputStream()));
    assertEquals(DelphiLintCli.EXIT_OK, code);
    assertTrue(out.toString().startsWith("Usage:"));
  }
}
