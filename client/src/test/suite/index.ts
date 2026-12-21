import * as path from 'path';
import * as Mocha from 'mocha';
import { glob } from 'glob';

function testPatterns(): string[] {
    const filter = (process.env.TEST_FILES || '').trim();
    if (!filter) {
        return ['**/*.test.js'];
    }
    return filter.split(',').map(p => p.trim()).filter(p => p).map(p => `**/${p}.test.js`);
}

export async function run(): Promise<void> {
    const mocha = new Mocha({
        ui: 'tdd',
        color: true,
        timeout: 90000,
    });

    const testsRoot = path.resolve(__dirname, '..');
    const patterns = testPatterns();
    const files = await glob(patterns, { cwd: testsRoot, nocase: true });

    if (files.length === 0) {
        throw new Error(`No test file matches TEST_FILES="${process.env.TEST_FILES}" (patterns: ${patterns.join(', ')})`);
    }

    // explicit sort to keep a stable execution order
    files.sort();
    console.log(`Running ${files.length} test file(s):\n  ${files.join('\n  ')}`);
    files.forEach(f => mocha.addFile(path.resolve(testsRoot, f)));

    // delay between tests so that the forked Frama-C processes can exit
    mocha.suite.afterEach(function (done) {
        setTimeout(done, 6000);
    });

    return new Promise((resolve, reject) => {
        mocha.run(failures => {
            if (failures > 0) {
                reject(new Error(`${failures} tests failed.`));
            } else {
                resolve();
            }
        });
    });
}