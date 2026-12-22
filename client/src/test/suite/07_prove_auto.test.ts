import * as assert from 'assert';
import * as vscode from 'vscode';
import { openBenchmark, activateExtension } from './helpers';

suite('proveAuto', () => {

    test('detects context and proves automatically', async function () {
        this.timeout(90000);

        await openBenchmark('display_ast/test.c');
        await activateExtension();

        const editor = vscode.window.activeTextEditor!;
        editor.selection = new vscode.Selection(206, 0, 206, 0);

        const res: any = await vscode.commands.executeCommand('provePO Cursor', 10);

        console.log('provePO Cursor response:', JSON.stringify(res)?.substring(0, 300));
        assert.ok(res, 'provePO Cursor returned no result (context not detected or proof failed)');
    });
});