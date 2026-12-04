'use strict';
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const {requiredWorkflows} = require('./usce-ci.cjs');
const sha = 'a'.repeat(40);
const context = {repo: {owner: 'UltraStar-CE', repo: 'USCE'}};

test('Trusted path rules distinguish docs, platform and automation changes', () => {
  const cases = [
    [['doc/demo.pas'], false, false],
    [['README.md', 'GOVERNANCE.md', 'branding/logo.png', 'game/languages/English.ini'], false, false],
    [['src/README.md', 'dists/linux/readme.txt', 'tools/readme.md'], false, false],
    [['src/deleted.pas', 'doc/renamed.md'], true, false],
    [['.github/workflows/main.yml', 'tools/test.cjs'], true, true],
    [Array.from({length: 3001}, (_, i) => `doc/${i}.md`).concat('extra/new.cpp'), true, false],
  ];
  for (const [files, platforms, automation] of cases) {
    const required = requiredWorkflows(files);
    assert.equal(required.includes('main.yml'), platforms);
    assert.equal(required.includes('usce-automation-check.yml'), automation);
  }
  for (const file of ['src/base/UMain.pas', 'new-code.pas', 'configure.ac', 'Makefile.in',
    'dists/linux/Makefile', 'CMakeLists.txt', 'sub/CMakeLists.txt', 'LICENSE', 'icons/usce.ico', 'game/plugins/test.usdx']) {
    assert(requiredWorkflows([file]).includes('main.yml'), file);
  }
});

test('only a verified capacity failure with all other PR checks green can leave the required check expected', async () => {
  const workflow = fs.readFileSync(path.join(__dirname, '../.github/workflows/main.yml'), 'utf8');
  const capacity = workflow.split('\n  capacity:\n')[1].split('\n  gate:\n')[0];
  const gate = workflow.split('\n  gate:\n')[1];
  assert.match(gate, /needs: \[scope, lint, automation, platforms, capacity\]/);
  assert.match(gate, /if: \$\{\{ always\(\) && github\.event_name == 'pull_request' \}\}/);
  assert.doesNotMatch(capacity + gate, /: write|pull_request_target/);
  assert.match(capacity, /persist-credentials: false/);
  const inspectIf = capacity.match(/if: >-\s*\$\{\{([\s\S]*?)\}\}/)[1];
  const name = gate.match(/name: >-\s*\$\{\{([\s\S]*?)\}\}/)[1];
  const script = gate.split('          script: |\n')[1].trimEnd().replace(/^            /gm, '');
  const inspect = capacity.split('          script: |\n')[1];
  async function check(jobs, diagnostic = false, event = 'pull_request') {
    const ctx = {needs: jobs, github: {event_name: event}, always: () => true};
    const capacityJob = {result: 'skipped', outputs: {}};
    if (vm.runInNewContext(inspectIf, ctx)) {
      try {
        await vm.runInNewContext('(async () => {' + inspect + '})()', {
          github: {}, context: {repo: context.repo, runId: 718}, process: {env: {GITHUB_RUN_ATTEMPT: '2'}},
          require: file => {
            assert.equal(file, './tools/macos-capacity.cjs');
            return {runMacCapacityFailed: async args => {
              assert.equal(args.run_id, 718);
              assert.equal(args.run_attempt, 2);
              if (diagnostic instanceof Error) throw diagnostic;
              return diagnostic;
            }};
          },
          core: {setOutput: (key, value) => { capacityJob.outputs[key] = String(value); }},
        });
        capacityJob.result = 'success';
      } catch (error) {
        if (error !== diagnostic) throw error;
        capacityJob.result = 'failure';
      }
    }
    ctx.needs = {...jobs, capacity: capacityJob};
    const display = vm.runInNewContext(name, ctx);
    if (event === 'pull_request') {
      try {
        vm.runInNewContext(script, {process: {env: {RESULTS: JSON.stringify(ctx.needs)}}, core: {notice() {}}});
      } catch (error) {
        error.checkName = display;
        throw error;
      }
    }
    return display;
  }
  const requiredName = 'Check trailing whitespace';
  const waitingName = 'Waiting for native macOS';
  const required = {
    scope: {result: 'success', outputs: {lint: 'true', automation: 'true', platforms: 'true'}},
    lint: {result: 'success'}, automation: {result: 'success'}, platforms: {result: 'success'},
  };
  const refused = {...required, platforms: {result: 'failure'}};
  assert.equal(await check(required), requiredName);
  assert.equal(await check(refused, true), waitingName);
  assert.equal(await check({...refused, platforms: {result: 'cancelled'}}, true), waitingName);
  assert.equal(await check({...refused, platforms: {result: 'abandoned'}}, true), waitingName);
  assert.equal(await check(refused, true, 'push'), 'Push build summary');
  for (const diagnostic of [false, undefined, 'true', new Error('GitHub API unavailable')]) {
    await assert.rejects(check(refused, diagnostic), {checkName: requiredName, message: /platforms:/});
  }
  for (const name of ['scope', 'lint', 'automation']) {
    await assert.rejects(check({...refused, [name]: {...required[name], result: 'failure'}}, true), {checkName: requiredName});
  }
  const codeOnly = {...refused, scope: {result: 'success', outputs: {...required.scope.outputs, automation: 'false'}},
    automation: {result: 'skipped'}};
  assert.equal(await check(codeOnly, true), waitingName);
  await assert.rejects(check({...codeOnly, automation: {result: 'success'}}, true));
  const docs = {scope: {result: 'success', outputs: {lint: 'false', automation: 'false', platforms: 'false'}},
    lint: {result: 'skipped'}, automation: {result: 'skipped'}, platforms: {result: 'skipped'}};
  assert.equal(await check(docs), requiredName);
  for (const [name, job] of Object.entries(required)) {
    for (const result of ['failure', 'cancelled', 'abandoned', 'skipped', null]) {
      await assert.rejects(check({...required, [name]: {...job, result}}));
    }
  }
  for (const name of ['lint', 'automation', 'platforms']) {
    const optional = {...required, scope: {result: 'success', outputs: {...required.scope.outputs, [name]: 'false'}}};
    assert.equal(await check({...optional, [name]: {result: 'skipped'}}), requiredName);
    await assert.rejects(check({...optional, [name]: {result: 'failure'}}));
    await assert.rejects(check({...optional, [name]: {result: 'success'}}));
    const missing = {...required.scope.outputs};
    delete missing[name];
    await assert.rejects(check({...required, scope: {result: 'success', outputs: missing}}));
  }
});

test('candidate builds require a protected tag with current trusted validation files', async () => {
  const fs = require('node:fs');
  const path = require('node:path');
  const vm = require('node:vm');
  const workflow = fs.readFileSync(path.join(__dirname, '../.github/workflows/candidate-validation.yml'), 'utf8');
  const script = workflow.split('          script: |')[1].split('\n  platforms:')[0];
  const files = ['.github/workflows/candidate-validation.yml', '.github/workflows/platform-builds.yml', 'tools/usce-ci.cjs'];
  async function resolve({tag = 'refs/tags/ci-validation-v5', protectedRef = 'true', staleFile} = {}) {
    const outputs = [];
    const github = {rest: {repos: {
      getCommit: async ({ref}) => ({data: {sha: ref === 'main' ? 'reviewed-sha' : 'candidate-sha'}}),
      getContent: async ({ref, path}) => {
        assert(['reviewed-sha', 'tag-sha'].includes(ref));
        return {data: {sha: ref === 'reviewed-sha' && path === staleFile ? 'changed' : path}};
      }
    }}};
    await vm.runInNewContext(`(async () => {${script}\n})()`, {
      github, context: {repo: context.repo, ref: tag, sha: 'tag-sha', payload: {repository: {default_branch: 'main'}}},
      process: {env: {REF_PROTECTED: protectedRef, CANDIDATE_REF: 'candidate'}},
      core: {setOutput: (name, value) => outputs.push([name, value])}
    });
    return outputs;
  }
  assert.deepEqual(await resolve(), [['sha', 'candidate-sha']]);
  await assert.rejects(resolve({tag: 'refs/heads/main'}), /protected ci-validation-v5/);
  await assert.rejects(resolve({protectedRef: 'false'}), /protected ci-validation-v5/);
  for (const staleFile of files) {
    await assert.rejects(resolve({staleFile}), error => error.message.includes(staleFile));
  }
});

test('candidate publisher requires every platform and whitespace on the resolved revision', async () => {
  const text = fs.readFileSync(path.join(__dirname, '../.github/workflows/candidate-validation.yml'), 'utf8');
  const body = text.slice(text.lastIndexOf('          script: |') + '          script: |'.length)
    .split('\n').map(line => line.replace(/^            /, '')).join('\n');
  const names = ['Build for Windows', 'Build for Linux', 'Build for MacOS (ARM)'];
  async function publish(results, lint = 'success', platform = 'success') {
    const statuses = [];
    const github = {paginate: async () => results, rest: {actions: {listJobsForWorkflowRun() {}},
      repos: {createCommitStatus: async value => { statuses.push(value); }}}};
    await vm.runInNewContext(`(async () => {${body}\n})()`, {github,
      context: {...context, serverUrl: 'https://github.com', runId: 123},
      require: require('node:module').createRequire(path.join(__dirname, '../package.json')),
      process: {env: {TARGET_SHA: sha, LINT_RESULT: lint, PLATFORM_RESULT: platform}}});
    assert(statuses.every(value => value.sha === sha));
    return statuses.find(value => value.context === 'Check trailing whitespace').state;
  }
  const jobs = names.map(name => ({name: 'Candidate platforms / ' + name, conclusion: 'success'}));
  assert.equal(await publish(jobs), 'success');
  assert.equal(await publish(jobs.slice(1)), 'failure');
  assert.equal(await publish([...jobs, jobs[0]]), 'failure');
  assert.equal(await publish(jobs, 'failure'), 'failure');
  assert.equal(await publish(jobs, 'success', 'cancelled'), 'failure');
  for (const result of ['failure', 'cancelled', 'skipped', null]) {
    for (const failed of jobs) {
      assert.equal(await publish(jobs.map(job => job === failed ? {...job, conclusion: result} : job)), 'failure');
    }
  }
});

test('macOS uses the upstream runner, targets and shared compiler cache', () => {
  const workflow = fs.readFileSync(path.join(__dirname, '../.github/workflows/platform-builds.yml'), 'utf8');
  const mac = workflow.split('\n  build_mac:\n')[1].split('\n  build_linux:\n')[0];
  assert.match(mac, /name: Build for MacOS \(\$\{\{ matrix\.arch == 'arm64' && 'ARM' \|\| 'x86' \}\}\)/);
  assert.match(mac, /runs-on: >-\s+\$\{\{ inputs\.release-version != '' && 'macos-15' \|\|/);
  const attempts = new Map();
  for (const [, list, label] of mac.matchAll(/contains\(fromJSON\('([^']+)'\), github\.run_attempt\) && '([^']+)'/g)) {
    for (const attempt of JSON.parse(list)) attempts.set(attempt, label);
  }
  for (let attempt = 1; attempt <= 51; attempt++) {
    assert.equal(attempts.get(attempt) || 'macos-15', ['macos-15', 'macos-26', 'xcode-27'][(attempt - 1) % 3]);
  }
  assert.match(mac, /inputs\.release-version != '' && '\["arm64","x86_64"\]' \|\| '\["arm64"\]'/);
  assert.match(mac, /FPC_CPU_TARGET=aarch64.*\n.*MAC_ARTIFACT_ARCH=ARM/);
  assert.match(mac, /FPC_CPU_TARGET=x86_64.*\n.*MAC_ARTIFACT_ARCH=x86/);
  assert.match(mac, /DEPLOYMENT_TARGET_ARM64: '11\.0'/);
  assert.match(mac, /DEPLOYMENT_TARGET_X86_64: '10\.15'/);
  assert.match(mac, /check-macos-targets\.py/);
  assert.doesNotMatch(mac, /continue-on-error|mac_retry_plan/);
  const keys = [...mac.matchAll(/^          key: (mac-fpc-.+)$/gm)].map(match => match[1]);
  assert.equal(keys.length, 2);
  assert.equal(keys[0], keys[1]);
  assert.doesNotMatch(keys[0], /matrix\.arch/);
  assert.match(mac, /if: inputs\.use-caches\n\s+uses: actions\/cache\/restore@v6/);
  assert.match(mac, /if: inputs\.use-caches && steps\.restore-fpc\.outputs\.cache-hit != 'true' && matrix\.arch == 'arm64'\n\s+uses: actions\/cache\/save@v6/);
});
