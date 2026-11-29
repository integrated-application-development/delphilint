{
DelphiLint Client
Copyright (C) 2024 Integrated Application Development

This program is free software; you can redistribute it and/or
modify it under the terms of the GNU Lesser General Public
License as published by the Free Software Foundation; either
version 3 of the License, or (at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
Lesser General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program. If not, see <https://www.gnu.org/licenses/>.
}
unit DelphiLintTest.LiveData;

interface

uses
    DUnitX.TestFramework
  ;

type
  [TestFixture]
  TLiveDataTest = class(TObject)
  public
    [Test]
    procedure TestIssueWithNoRangeIsSetToEntireFirstLine;
    [Test]
    procedure TestWrongNumberOfAssociatedLinesRaisesRangeError;
    [Test]
    procedure TestTransfersMetadataWhenHasMetadata;
    [Test]
    procedure TestTransfersMetadataWhenNotHasMetadata;
    [Test]
    procedure TestUpdateTetherOnUnchangedLineStaysTethered;
    [Test]
    procedure TestUpdateTetherOnChangedLineIsUntethered;
    [Test]
    procedure TestUpdateTetherOnChangedRangeIsUntethered;
    [Test]
    procedure TestUpdateTetherOnUnchangedLineStaysTetheredMultiline;
    [Test]
    procedure TestUpdateTetherOnChangedLineIsUntetheredMultiline;
    [Test]
    procedure TestUpdateTetherOnChangedRangeIsUntetheredMultiline;
    [Test]
    procedure TestCannotRetether;
    [Test]
    procedure TestUntetherEventTrigger;
    [Test]
    procedure TestUpdateTetherOnChangedWhitespaceIsUntethered;
    [TestCase('Down', '3')]
    [TestCase('Up', '-5')]
    [TestCase('Zero', '0')]
    procedure TestMoveLine(Delta: Integer);
    [Test]
    procedure TestNewLineMoveSession;
    [Test]
    procedure TestIssueUntetherPropagatesToQuickFixes;
    [Test]
    procedure TestTransfersQuickFixes;
  end;

implementation

uses
    System.SysUtils
  , System.Generics.Collections
  , DelphiLint.LiveData
  , DelphiLint.Data
  ;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestTransfersMetadataWhenHasMetadata;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create(
    'rk1',
    'msg',
    'abc.pas',
    nil,
    TIssueMetadata.Create(
      'myassignee',
      issReopened,
      'creationdate'
    ));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abc'], True);
    Assert.IsTrue(LiveIssue.HasMetadata);
    Assert.AreEqual(LiveIssue.Assignee, 'myassignee');
    Assert.AreEqual(LiveIssue.Status, issReopened);
    Assert.AreEqual(LiveIssue.CreationDate, 'creationdate');
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestTransfersMetadataWhenNotHasMetadata;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create(
    'rk1',
    'msg',
    'abc.pas',
    nil,
    TIssueMetadata.Create(
      'myassignee',
      issReopened,
      'creationdate'
    ));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abc'], False);
    Assert.IsFalse(LiveIssue.HasMetadata);
    Assert.AreEqual(LiveIssue.Assignee, 'myassignee');
    Assert.AreEqual(LiveIssue.Status, issReopened);
    Assert.AreEqual(LiveIssue.CreationDate, 'creationdate');
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestTransfersQuickFixes;

  function BuildQuickFixes: TObjectList<TQuickFix>;
  var
    TextEdits: TObjectList<TQuickFixTextEdit>;
  begin
    Result := TObjectList<TQuickFix>.Create;

    TextEdits := TObjectList<TQuickFixTextEdit>.Create;
    TextEdits.Add(TQuickFixTextEdit.Create('foo replacement', TRange.Create(5, 4, 7, 9)));
    Result.Add(TQuickFix.Create('qf1', TextEdits));
  end;

var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
  QuickFix: TLiveQuickFix;
  Edit: TLiveTextEdit;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 0, 5, 12), nil, BuildQuickFixes);

  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abc'], False);
    Assert.AreEqual<NativeInt>(1, LiveIssue.QuickFixes.Count);

    QuickFix := LiveIssue.QuickFixes[0];
    Assert.AreEqual('qf1', QuickFix.Message);
    Assert.AreEqual<NativeInt>(1, QuickFix.TextEdits.Count);

    Edit := QuickFix.TextEdits[0];
    Assert.AreEqual(Edit.Replacement, 'foo replacement');
    Assert.AreEqual(0, Edit.RelativeStartLine);
    Assert.AreEqual(2, Edit.RelativeEndLine);
    Assert.AreEqual(4, Edit.StartLineOffset);
    Assert.AreEqual(9, Edit.EndLineOffset);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestCannotRetether;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcdEFGHJKLMNOPQrstu']);
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(5, 'abcdEFGHJKLMNOPQr__u');
    Assert.IsFalse(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(5, 'abcdEFGHJKLMNOPQrstu');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUntetherEventTrigger;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
  Notified: Boolean;
  NotifiedLine: Integer;
begin
  Notified := False;
  NotifiedLine := -1;

  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcdEFGHJKLMNOPQrstu']);
    LiveIssue.OnUntethered.AddListener(
      procedure(const Line: Integer) begin
        Notified := True;
        NotifiedLine := Line;
      end
    );
    Assert.IsTrue(LiveIssue.IsTethered);
    Assert.IsFalse(Notified);

    LiveIssue.UpdateTether(5, 'abcdEFGHJKLMNOPQr__u');
    Assert.IsFalse(LiveIssue.IsTethered);
    Assert.IsTrue(Notified);
    Assert.AreEqual(5, NotifiedLine);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnChangedLineIsUntethered;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcdEFGHJKLMNOPQrstu']);
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(5, 'abcdEFGHJKLMNOPQr__u');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnChangedLineIsUntetheredMultiline;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 7, 2));
  try
    LiveIssue := TLiveIssueImpl.Create(
      IssueData,
      [
        'abcdEFGH',
        'IJKLMNOP',
        'QRstuvxy'
      ]
    );
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(7, 'QRst_____');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnChangedRangeIsUntethered;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcdEFGHJKLMNOPQrstu']);
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(5, 'abcdEFGH_KLMNOPQrstu');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnChangedRangeIsUntetheredMultiline;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 7, 2));
  try
    LiveIssue := TLiveIssueImpl.Create(
      IssueData,
      [
        'abcdEFGH',
        'IJKLMNOP',
        'QRstuvxy'
      ]
    );
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(6, 'I  LM__P');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnChangedWhitespaceIsUntethered;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcd  GHJ LMN PQrstu']);
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(5, 'abcd    GHJ  LMNPQrstu');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnUnchangedLineStaysTethered;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16));
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcdEFGHJKLMNOPQrstu']);
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(5, 'abcdEFGHJKLMNOPQrstu');
    Assert.IsTrue(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestUpdateTetherOnUnchangedLineStaysTetheredMultiline;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 7, 2));
  try
    LiveIssue := TLiveIssueImpl.Create(
      IssueData,
      [
        'abcdEFGH',
        'IJKLMNOP',
        'QRstuvxy'
      ]
    );
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(6, 'IJKLMNOP');
    Assert.IsTrue(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestWrongNumberOfAssociatedLinesRaisesRangeError;
var
  IssueData: TLintIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(4, 0, 4, 26));
  try
    Assert.WillRaise(
      procedure begin
        FreeAndNil(TLiveIssueImpl.Create(IssueData, ['abc', 'def'], False));
      end
    );
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestIssueUntetherPropagatesToQuickFixes;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
  QuickFixes: TObjectList<TQuickFix>;
begin
  QuickFixes := TObjectList<TQuickFix>.Create;
  QuickFixes.Add(TQuickFix.Create('qf1', TObjectList<TQuickFixTextEdit>.Create));
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 5, 16), nil, QuickFixes);
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abcdEFGHJKLMNOPQrstu']);
    Assert.IsTrue(LiveIssue.QuickFixes[0].Tethered);
    LiveIssue.UpdateTether(5, 'abcdEFGHJKPQrstu');
    Assert.IsFalse(LiveIssue.QuickFixes[0].Tethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestIssueWithNoRangeIsSetToEntireFirstLine;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', nil);
  try
    LiveIssue := TLiveIssueImpl.Create(IssueData, ['abc'], False);
    Assert.AreEqual(LiveIssue.StartLine, 1);
    Assert.AreEqual(LiveIssue.EndLine, 1);
    Assert.AreEqual(LiveIssue.StartLineOffset, 0);
    Assert.AreEqual(LiveIssue.EndLineOffset, 0);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestMoveLine(Delta: Integer);
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 7, 2));
  try
    LiveIssue := TLiveIssueImpl.Create(
      IssueData,
      [
        'abcdEFGH',
        'IJKLMNOP',
        'QRstuvxy'
      ]
    );

    Assert.AreEqual(LiveIssue.StartLine, 5);
    Assert.AreEqual(LiveIssue.EndLine, 7);
    Assert.AreEqual(LiveIssue.OriginalStartLine, 5);
    Assert.AreEqual(LiveIssue.OriginalEndLine, 7);
    LiveIssue.LinesMoved := Delta;
    Assert.AreEqual(LiveIssue.StartLine, 5 + Delta);
    Assert.AreEqual(LiveIssue.EndLine, 7 + Delta);
    Assert.AreEqual(LiveIssue.OriginalStartLine, 5);
    Assert.AreEqual(LiveIssue.OriginalEndLine, 7);

    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(6 + Delta, 'IJKLMNOP');
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(6 + Delta, 'abc');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

procedure TLiveDataTest.TestNewLineMoveSession;
var
  IssueData: TLintIssue;
  LiveIssue: ILiveIssue;
begin
  IssueData := TLintIssue.Create('rk1', 'msg', 'abc.pas', TRange.Create(5, 4, 7, 2));
  try
    LiveIssue := TLiveIssueImpl.Create(
      IssueData,
      [
        'abcdEFGH',
        'IJKLMNOP',
        'QRstuvxy'
      ]
    );

    Assert.AreEqual(LiveIssue.StartLine, 5);
    Assert.AreEqual(LiveIssue.EndLine, 7);
    Assert.AreEqual(LiveIssue.OriginalStartLine, 5);
    Assert.AreEqual(LiveIssue.OriginalEndLine, 7);
    LiveIssue.LinesMoved := 5;
    LiveIssue.NewLineMoveSession;
    Assert.AreEqual(LiveIssue.StartLine, 10);
    Assert.AreEqual(LiveIssue.EndLine, 12);
    Assert.AreEqual(LiveIssue.OriginalStartLine, 10);
    Assert.AreEqual(LiveIssue.OriginalEndLine, 12);

    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(11, 'IJKLMNOP');
    Assert.IsTrue(LiveIssue.IsTethered);
    LiveIssue.UpdateTether(11, 'abc');
    Assert.IsFalse(LiveIssue.IsTethered);
  finally
    FreeAndNil(IssueData);
  end;
end;

//______________________________________________________________________________________________________________________

initialization
  TDUnitX.RegisterTestFixture(TLiveDataTest);

end.
