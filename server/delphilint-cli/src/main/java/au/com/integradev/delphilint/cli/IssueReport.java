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

import au.com.integradev.delphilint.analysis.DelphiIssue;
import au.com.integradev.delphilint.analysis.TextRange;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.SerializationFeature;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Comparator;
import java.util.List;
import java.util.stream.Collectors;

/**
 * The JSON report. Each issue has the fields of the server's ANALYZE result ({@code ruleKey},
 * {@code message}, {@code file} as an absolute path, {@code range}, {@code metadata}), so that
 * clients of the server can switch to the CLI without changing their parsing.
 */
@JsonInclude(JsonInclude.Include.NON_NULL)
public final class IssueReport {
  public final int analyzedFiles;
  public final long durationMs;
  public final List<Issue> issues;

  IssueReport(int analyzedFiles, long durationMs, List<Issue> issues) {
    this.analyzedFiles = analyzedFiles;
    this.durationMs = durationMs;
    this.issues = issues;
  }

  /** Builds the report, sorted by file, line, column and rule key for stable output. */
  static IssueReport of(
      Collection<DelphiIssue> delphiIssues, Path baseDir, int analyzedFiles, long durationMs) {
    List<Issue> issues =
        delphiIssues.stream()
            .map(issue -> Issue.of(issue, baseDir))
            .sorted(
                Comparator.comparing((Issue issue) -> issue.file)
                    .thenComparingInt(issue -> issue.range == null ? 0 : issue.range.getStartLine())
                    .thenComparingInt(
                        issue -> issue.range == null ? 0 : issue.range.getStartOffset())
                    .thenComparing(issue -> issue.ruleKey))
            .collect(Collectors.toList());
    return new IssueReport(analyzedFiles, durationMs, issues);
  }

  void write(OutputStream out) throws IOException {
    new ObjectMapper().enable(SerializationFeature.INDENT_OUTPUT).writeValue(out, this);
  }

  /** One issue of the report. */
  @JsonInclude(JsonInclude.Include.NON_NULL)
  public static final class Issue {
    public final String ruleKey;
    public final String message;
    public final String file;
    public final TextRange range;
    public final Metadata metadata;

    private Issue(String ruleKey, String message, String file, TextRange range, Metadata metadata) {
      this.ruleKey = ruleKey;
      this.message = message;
      this.file = file;
      this.range = range;
      this.metadata = metadata;
    }

    static Issue of(DelphiIssue issue, Path baseDir) {
      DelphiIssue.RemoteMetadata remote = issue.getMetadata();
      return new Issue(
          issue.getRuleKey(),
          issue.getMessage(),
          baseDir.resolve(issue.getFile()).toString(),
          issue.getTextRange(),
          remote == null
              ? null
              : new Metadata(
                  remote.getAssignee(),
                  remote.getCreationDate(),
                  remote.getStatus() == null ? null : remote.getStatus().name()));
    }
  }

  /** Issue data from SonarQube (connected mode only). */
  @JsonInclude(JsonInclude.Include.NON_NULL)
  public static final class Metadata {
    public final String assignee;
    public final String creationDate;
    public final String status;

    Metadata(String assignee, String creationDate, String status) {
      this.assignee = assignee;
      this.creationDate = creationDate;
      this.status = status;
    }
  }
}
