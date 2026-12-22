import * as assert from 'assert';
import * as vscode from 'vscode';
import { openBenchmark, activateExtension } from './helpers';

suite('proveAuto', () => {

    test('detects context and proves automatically', async function () {
        this.timeout(90000);

        await openBenchmark('display_ast/test.c');
        await activateExtension();

        const editor = vscode.window.activeTextEditor!;
        const doc = editor.document;

     
        const defLine = [...Array(doc.lineCount).keys()]
            .find(i => /\bpublic_max\s*\(/.test(doc.lineAt(i).text) && !doc.lineAt(i).text.trim().endsWith(';'));
        assert.ok(defLine !== undefined, "definition of 'public_max' not found in display_ast/test.c");
        const cursorLine = defLine! + 2;   // first statement of the body
        editor.selection = new vscode.Selection(cursorLine, 0, cursorLine, 0);
        console.log(`Cursor on line ${cursorLine + 1}: ${doc.lineAt(cursorLine).text.trim()}`);

       
        const res: any = await vscode.commands.executeCommand('provePO Cursor', 10);

        console.log('provePO Cursor response:', JSON.stringify(res)?.substring(0, 300));
        assert.ok(res, 'provePO Cursor returned no result (context not detected or proof failed)');
    });
});