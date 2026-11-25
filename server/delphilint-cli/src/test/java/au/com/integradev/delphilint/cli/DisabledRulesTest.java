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
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

class DisabledRulesTest {
  @Test
  void parsesKeysCommentsAndPrefixes() {
    var keys =
        DisabledRules.parse(
            List.of(
                "# header",
                "TooLongLine",
                "  MixedNames  # trailing comment",
                "",
                "other-repo:SomeRule",
                "TooLongLine"));

    assertEquals(
        Set.of(
            "community-delphi:TooLongLine", "community-delphi:MixedNames", "other-repo:SomeRule"),
        keys);
  }

  @Test
  void missingFileIsAnError(@TempDir Path dir) {
    assertThrows(CliException.class, () -> DisabledRules.read(dir.resolve("missing.txt")));
  }
}
