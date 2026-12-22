import * as path from 'path';
import * as cp from 'child_process';
import * as fs from 'fs';
import {
    runTests,
    downloadAndUnzipVSCode,
    resolveCliArgsFromVSCodeExecutablePath
} from '@vscode/test-electron';

const VSCODE_VERSION = process.env.VSCODE_TEST_VERSION || '1.115.0';
const EXTENSION_ID = 'innov-org.acsl-lsp';

// SKIP_BUILD=1 (CI): reuse the VSIX built by the Jenkins "Package VSIX" stage (client/vsix/*.vsix)
// instead of compiling and packaging again for each test category.
function getVsix(clientRoot: string, pkg: any): string {
    if (process.env.SKIP_BUILD === '1') {
        const dir = path.join(clientRoot, 'vsix');
        const prefix = `${pkg.name}-${pkg.version}`;
        const found = fs.existsSync(dir)
            ? fs.readdirSync(dir).filter(f => f.startsWith(prefix) && f.endsWith('.vsix'))
            : [];
        if (found.length !== 1) {
            throw new Error(`SKIP_BUILD=1: expected exactly one ${prefix}*.vsix in ${dir}, found ${found.length}: ${found.join(', ')}`);
        }
        console.log(`== Reusing VSIX: vsix/${found[0]} ==`);
        return path.join(dir, found[0]);
    }

    const vsixPath = path.join(clientRoot, `${pkg.name}-${pkg.version}.vsix`);
    console.log('== Compiling ==');
    cp.execSync('npm run compile', { cwd: clientRoot, stdio: 'inherit' });

    console.log('== Packaging the VSIX ==');
    // vsce Node API: works with a local or a global vsce install
    cp.execSync(
        `node -e "require('@vscode/vsce').createVSIX({ packagePath: process.argv[1] })` +
        `.catch(e => { console.error(e); process.exit(1); })" "${vsixPath}"`,
        { cwd: clientRoot, stdio: 'inherit' }
    );
    if (!fs.existsSync(vsixPath)) {
        throw new Error(`VSIX not generated: ${vsixPath}`);
    }
    return vsixPath;
}

// The test VS Code keeps installed extensions between runs (and the Artifactory zip may ship one).
// Installing the same version again can keep the old code, so remove every installed copy first.
function removeInstalledCopies(cliArgs: string[]) {
    const extDirArg = cliArgs.find(a => a.startsWith('--extensions-dir='));
    if (!extDirArg) return;
    const extDir = extDirArg.substring('--extensions-dir='.length);
    if (!fs.existsSync(extDir)) return;
    for (const entry of fs.readdirSync(extDir)) {
        if (entry.toLowerCase().startsWith(EXTENSION_ID + '-')) {
            console.log(`Removing old install: ${entry}`);
            fs.rmSync(path.join(extDir, entry), { recursive: true, force: true });
        }
    }
    // VS Code's index of installed extensions: rebuilt on the next install
    fs.rmSync(path.join(extDir, 'extensions.json'), { force: true });
}

async function main() {
    try {
        const clientRoot = path.resolve(__dirname, '../../');
        const extensionTestsPath = path.resolve(__dirname, './suite/index');
        const workspacePath = path.resolve(clientRoot, 'benchmarks');
        const pkg = JSON.parse(fs.readFileSync(path.join(clientRoot, 'package.json'), 'utf8'));

        // Tests run from an empty "development extension": the real extension is the installed VSIX.
        const emptyExtDir = path.join(clientRoot, '.empty-ext-dev');
        fs.mkdirSync(emptyExtDir, { recursive: true });

        const vsixPath = getVsix(clientRoot, pkg);

        console.log('== Test VS Code ==');
        const vscodeExecutablePath = await downloadAndUnzipVSCode(VSCODE_VERSION);
        const [cliPath, ...cliArgs] = resolveCliArgsFromVSCodeExecutablePath(vscodeExecutablePath);

        console.log('== Installing the VSIX ==');
        removeInstalledCopies(cliArgs);
        const install = cp.spawnSync(
            cliPath,
            [...cliArgs, '--install-extension', vsixPath, '--force'],
            { encoding: 'utf-8', stdio: 'inherit' }
        );
        if (install.status !== 0) {
            throw new Error('VSIX installation failed');
        }

        console.log('== Running the tests ==');
        await runTests({
            vscodeExecutablePath,
            extensionDevelopmentPath: emptyExtDir,
            extensionTestsPath,
            extensionTestsEnv: {
                ...process.env,
                VSCODE_SKIP_DOWNLOAD: 'true'
            },
            launchArgs: [
                workspacePath,
                '--disable-workspace-trust'
            ]
        });
    } catch (err) {
        console.error('Failed to run tests', err);
        process.exit(1);
    }
}

main();