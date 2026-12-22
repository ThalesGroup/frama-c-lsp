#!/usr/bin/env groovy
// acsl-lsp (L1): build the client and the Frama-C plugin, package the VSIX, run the E2E tests by category.

def opam(String cmd) {
    sh "eval \$(opam env) > /dev/null && ${cmd}"
}

// One E2E category = the test files matching TEST_FILES, in a fresh VS Code instance (xvfb).
def e2e(String pattern) {
    dir('client') {
        withEnv(["TEST_FILES=${pattern}", "SKIP_BUILD=1"]) {
            opam 'xvfb-run -a npm test -- --logLevel=off'
        }
    }
}

pipeline {
    agent { label 'DBOUCHENNA_VM2_Linux' }

    options {
        timeout(time: 60, unit: 'MINUTES')
        timestamps()
        buildDiscarder(logRotator(numToKeepStr: '20', artifactNumToKeepStr: '10'))
    }

    environment {
        PATH        = "/home/user/.nvm/versions/node/v22.14.0/bin:/opt/ant/bin:${env.PATH}"
        VSIX_TARGET = 'linux-x64'
    }

    stages {
        stage('Dependencies') {
            steps {
                dir('client') {
                    // KEEP the withCredentials([...]) list of the current Jenkinsfile here (Artifactory L1/L2).
                    withCredentials([
                        usernamePassword(credentialsId: "eddc7593-09ea-4939-96f8-6d455dfa4101", usernameVariable: 'ARTIFACTORYL1_EMEA_USERNAME', passwordVariable: 'ARTIFACTORYL1_EMEA_API_KEY'),
                        usernamePassword(credentialsId: "22c9bebb-a044-4183-bbe5-53c052ac9201", usernameVariable: 'ARTIFACTORYL2_EMEA_USERNAME', passwordVariable: 'ARTIFACTORYL2_EMEA_API_KEY'),
                    ]){
                        echo 'Downloading the VS Code test dependencies from Artifactory...'
                        sh 'bash ./downloadartifacts.sh'
                    }
                    sh '''
                        ln -sf ../typescript/bin/tsc node_modules/.bin/tsc
                        chmod +x node_modules/typescript/bin/tsc
                        find .vscode-test -type f -exec chmod +x {} + 2>/dev/null || true
                    '''
                }
            }
        }

        stage('Build client') {
            steps {
                dir('client') {
                    sh 'rm -rf out/ && npm run compile && chmod +x run.sh'
                }
            }
        }

        stage('Build server') {
            steps {
                dir('server') {
                    opam 'dune build && dune install && frama-c -version && frama-c -plugins | grep -i lsp'
                }
            }
        }

        stage('Package VSIX') {
            steps {
                dir('client') {
                    sh '''
                        VERSION=$(node -p "require('./package.json').version")
                        OUT="vsix/acsl-lsp-${VERSION}-${VSIX_TARGET}.vsix"
                        mkdir -p vsix
                        # vsce Node API (same as "vsce package --target ... --out ...")
                        node -e "require('@vscode/vsce').createVSIX({ target: process.env.VSIX_TARGET, packagePath: process.argv[1] })
                                   .catch(e => { console.error(e); process.exit(1); })" "$OUT"
                        ls -l "$OUT"
                    '''
                }
            }
        }

                stage('E2E tests') {
            stages {
                stage('WP proofs') {
    options { timeout(time: 20, unit: 'MINUTES') }
    steps {
        sh '''( sleep 240
                echo "=== PROBE: processes ==="; ps -ef | grep -E "frama-c|alt-ergo|why3" | grep -v grep
                echo "=== PROBE: ports ===";     ss -tanp 2>/dev/null | grep -E ":800[56]" ) &'''
        e2e('02_prove_po')
    }
}
            }
        }
    }

    post {
        always {
            sh '''
  echo "=== source ===";    grep -c presetArgs client/src/extension.ts || true
  echo "=== compiled ===";  grep -c presetArgs client/out/extension.js || true
  echo "=== installed ==="; grep -rc presetArgs client/.vscode-test/extensions/innov-org.acsl-lsp-*/out/extension.js || true
'''
            archiveArtifacts artifacts: 'client/vsix/*.vsix', allowEmptyArchive: true, fingerprint: true
                        sh 'cat client/testFixture/.vscode/settings.json || true'
            archiveArtifacts artifacts: 'client/testFixture/.vscode/settings.json, client/testFixture/.frama-c/**, client/.vscode-test/user-data/logs/**', allowEmptyArchive: true
        }
        success { echo 'OK: VSIX built and all E2E categories passed.' }
        failure { echo 'FAILED: see the first red stage in the Pipeline Overview.' }
    }
}