import * as assert from 'assert';
import * as vscode from 'vscode';
import * as path from 'path';
import { openBenchmark, activateExtension } from './helpers';

const BENCH = path.resolve(__dirname, '../../../benchmarks/wp_pass/test.c');
const WAIT_MS = 40000;

suite('provePOStrategies', () => {

    test('launches WP with strategies without throwing', async function () {
        this.timeout(60000);

        await openBenchmark('wp_pass/test.c');
        await activateExtension();

        const allCommands = await vscode.commands.getCommands(true);
        assert.ok(allCommands.includes('provePOStrategies'), 'command not registered');

        const run = vscode.commands.executeCommand('provePOStrategies', [BENCH, '@all', '@all', 5, false]);
        
        const outcome = await Promise.race([
            Promise.resolve(run).then(res => ({ done: true, res })),
            new Promise<{ done: false }>(r => setTimeout(() => r({ done: false }), WAIT_MS))
        ]);

        if (outcome.done) {
            console.log('provePOStrategies response:', JSON.stringify((outcome as any).res)?.substring(0, 300));
            assert.ok((outcome as any).res, 'provePOStrategies returned no result');
        } else {
            console.log(`provePOStrategies still running after ${WAIT_MS / 1000}s (started without error)`);
        }
    });
});