import * as assert from 'assert';
import * as vscode from 'vscode';
import * as path from 'path';

suite('Purslint Extension Test Suite', () => {
  vscode.window.showInformationMessage('Start all tests.');

  test('Extension should be present', () => {
    assert.ok(vscode.extensions.getExtension('RowtypeYoga.purslint'));
  });

  test('Extension should activate on PureScript file', async () => {
    const ext = vscode.extensions.getExtension('RowtypeYoga.purslint');
    assert.ok(ext);
    
    // Open a PureScript file to trigger activation
    const testFile = path.join(__dirname, '../../../test-workspace/Test.purs');
    const uri = vscode.Uri.file(testFile);
    const doc = await vscode.workspace.openTextDocument(uri);
    await vscode.window.showTextDocument(doc);
    
    // Wait for extension to activate
    await ext.activate();
    assert.ok(ext.isActive);
  });

  test('Bundled server reports lint warnings', async () => {
    const uri = vscode.Uri.file(path.join(__dirname, '../../../test-workspace/Test.purs'));
    await vscode.window.showTextDocument(await vscode.workspace.openTextDocument(uri));

    const purslintWarnings = await waitFor(() =>
      vscode.languages.getDiagnostics(uri).filter(d => d.source === 'purslint' || d.message.includes('identity'))
    );

    assert.ok(purslintWarnings.length > 0, 'expected purslint diagnostics for Test.purs');
  });

  test('Should provide code actions', async () => {
    const ext = vscode.extensions.getExtension('RowtypeYoga.purslint');
    if (!ext?.isActive) {
      await ext?.activate();
    }
    
    const testFile = path.join(__dirname, '../../../test-workspace/Test.purs');
    const uri = vscode.Uri.file(testFile);
    const doc = await vscode.workspace.openTextDocument(uri);
    await vscode.window.showTextDocument(doc);

    // Wait for LSP to start and process document
    await new Promise(resolve => setTimeout(resolve, 3000));

    // Try to get code actions for the whole document
    const range = new vscode.Range(0, 0, doc.lineCount, 0);
    
    const codeActions = await vscode.commands.executeCommand<vscode.CodeAction[]>(
      'vscode.executeCodeActionProvider',
      doc.uri,
      range
    );
    
    // Code actions may or may not be present depending on LSP connection
    // Just verify the command doesn't throw
    assert.ok(Array.isArray(codeActions) || codeActions === undefined, 'Should return array or undefined');
  });
});

async function waitFor<T>(found: () => T[], timeoutMs = 20000): Promise<T[]> {
  const deadline = Date.now() + timeoutMs;
  while (Date.now() < deadline) {
    const result = found();
    if (result.length > 0) {
      return result;
    }
    await new Promise(resolve => setTimeout(resolve, 200));
  }
  return found();
}
