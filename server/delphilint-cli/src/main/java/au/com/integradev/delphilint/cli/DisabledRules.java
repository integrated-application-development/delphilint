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
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

/** Reads the rule keys to disable in standalone mode. */
public final class DisabledRules {
  static final String DEFAULT_REPOSITORY = "community-delphi";

  private DisabledRules() {
    // utility class
  }

  /**
   * Reads a rules file: one rule key per line, {@code #} starts a comment, blank lines are ignored.
   * Keys without a repository prefix get {@code community-delphi:}.
   *
   * @throws CliException if the file cannot be read. A missing file is an error rather than "no
   *     rules disabled", so that a typo does not silently switch to another rule set.
   */
  public static Set<String> read(Path rulesFile) {
    List<String> lines;
    try {
      lines = Files.readAllLines(rulesFile, StandardCharsets.UTF_8);
    } catch (IOException e) {
      throw new CliException("Could not read rules file " + rulesFile + ": " + e.getMessage(), e);
    }
    return parse(lines);
  }

  static Set<String> parse(List<String> lines) {
    Set<String> keys = new LinkedHashSet<>();
    for (String line : lines) {
      int comment = line.indexOf('#');
      String key = (comment >= 0 ? line.substring(0, comment) : line).strip();
      if (key.isEmpty()) {
        continue;
      }
      keys.add(key.contains(":") ? key : DEFAULT_REPOSITORY + ":" + key);
    }
    return keys;
  }
}
