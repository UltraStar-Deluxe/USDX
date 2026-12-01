'use strict';
const test = require('node:test');
const assert = require('node:assert/strict');
const {requiredWorkflows, waitForBuilds} = require('./usce-ci.cjs');
const sha = 'a'.repeat(40);
const context = {repo: {owner: 'UltraStar-CE', repo: 'USCE'}, payload: {pull_request: {head: {sha}}}};
const run = (conclusion, id = 1, head_sha = sha) => ({id, head_sha, event: 'pull_request', status: 'completed', conclusion});
function fixture(files, responses) {
  let time = 0;
  const calls = [];
  return {calls, args: {files, context, core: {info() {}}, now: () => time,
    timeoutMs: 50, pollMs: 10, sleep: async ms => { time += ms; },
    github: {rest: {actions: {listWorkflowRuns: async args => {
      calls.push(args);
      return {data: {workflow_runs: responses(args.workflow_id, calls.length)}};
    }}}}}};
}

test('README, policy, translation and banner changes need no build workflow', async () => {
  const f = fixture(['README.md', 'GOVERNANCE.md', 'branding/logo.png', 'languages/English.ini'], () => { throw Error('Unexpected build API call'); });
  assert.deepEqual(requiredWorkflows(f.args.files), []);
  await waitForBuilds(f.args);
  assert.equal(f.calls.length, 0);
});
test('code, build files, resources and deleted code require platform validation', () => {
  for (const file of ['src/base/UMain.pas', 'new-code.pas', 'configure.ac', 'Makefile.in',
    'dists/linux/Makefile', 'CMakeLists.txt', 'sub/CMakeLists.txt', 'LICENSE', 'icons/usce.ico', 'game/plugins/test.usdx']) {
    assert(requiredWorkflows([file]).includes('main.yml'), file);
  }
  assert.deepEqual(requiredWorkflows(['src/deleted.pas', 'doc/renamed.md']), ['main.yml']);
  assert.deepEqual(requiredWorkflows(['src/README.md', 'dists/linux/readme.txt']), []);
});
test('workflow and tooling changes also require automation tests', () => {
  assert.deepEqual(requiredWorkflows(['.github/workflows/main.yml']), ['main.yml', 'usce-automation-check.yml']);
  assert.deepEqual(requiredWorkflows(['tools/usce-ci.cjs']), ['main.yml', 'usce-automation-check.yml']);
});
test('failed, cancelled and skipped build workflows cannot satisfy the gate', async () => {
  for (const result of ['failure', 'cancelled', 'skipped', 'timed_out', 'neutral']) {
    const f = fixture(['src/a.pas'], () => [run(result)]);
    await assert.rejects(waitForBuilds(f.args), /Required main.yml finished/);
  }
});
test('a green workflow from a different revision or an older failed-attempt replacement is insufficient', async () => {
  const wrong = fixture(['src/a.pas'], () => [run('success', 10, 'b'.repeat(40))]);
  await assert.rejects(waitForBuilds(wrong.args), /did not finish/);
  const latest = fixture(['src/a.pas'], () => [run('success', 1), run('failure', 2)]);
  await assert.rejects(waitForBuilds(latest.args), /finished with failure/);
});
test('missing build runs fail closed and queued runs can finish successfully', async () => {
  const absent = fixture(['src/a.pas'], () => []);
  await assert.rejects(waitForBuilds(absent.args), /did not finish/);
  const pending = fixture(['src/a.pas'], (_, call) => call === 1
    ? [{...run(null), status: 'queued'}] : [run('success')]);
  await waitForBuilds(pending.args);
  assert.equal(pending.calls.length, 2);
  assert(pending.calls.every(call => call.head_sha === sha));
});
test('the default gate can wait over an hour for a platform build', async () => {
  const f = fixture(['src/a.pas'], (_, call) => call === 1
    ? [{...run(null), status: 'in_progress'}] : [run('success')]);
  delete f.args.timeoutMs;
  f.args.pollMs = 65 * 60 * 1000;
  await waitForBuilds(f.args);
  assert.equal(f.calls.length, 2);
});

test('successful platform builds do not hide failed automation checks', async () => {
  const f = fixture(['tools/usce-ci.cjs'], workflow => [run(workflow === 'main.yml' ? 'success' : 'failure')]);
  await assert.rejects(waitForBuilds(f.args), /Required usce-automation-check.yml finished/);
});

test('large PRs receive an actionable error when GitHub truncates the workflow path filter', async () => {
  const files = Array.from({length: 3001}, (_, i) => `doc/${i}.md`).concat('src/a.pas');
  const f = fixture(files, () => []);
  f.args.timeoutMs = 120000;
  f.args.pollMs = 20000;
  await assert.rejects(waitForBuilds(f.args), /Split the change into smaller PRs/);
  assert.equal(f.calls.length, 4);
  const complete = fixture(files, () => [run('success')]);
  await waitForBuilds(complete.args);
});

test('candidate publisher requires every platform and whitespace on the resolved revision', async () => {
  const fs = require('node:fs');
  const path = require('node:path');
  const vm = require('node:vm');
  const text = fs.readFileSync(path.join(__dirname, '../.github/workflows/candidate-validation.yml'), 'utf8');
  const body = text.slice(text.lastIndexOf('          script: |') + '          script: |'.length)
    .split('\n').map(line => line.replace(/^            /, '')).join('\n');
  const names = ['Build for Windows', 'Build for Linux', 'Build for MacOS (ARM)', 'Build for MacOS (x86)'];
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
  const jobs = names.map(name => ({name: 'Candidate platforms / ' + name, conclusion: 'success',
    steps: [{name: 'Record successful build', conclusion: 'success'}]}));
  assert.equal(await publish(jobs), 'success');
  assert.equal(await publish(jobs.slice(1)), 'failure');
  assert.equal(await publish([...jobs, jobs[0]]), 'failure');
  assert.equal(await publish(jobs, 'failure'), 'failure');
  assert.equal(await publish(jobs, 'success', 'cancelled'), 'failure');
  for (const result of ['failure', 'cancelled', 'skipped', null]) {
    assert.equal(await publish(jobs.map((job, i) => i === 0 ? {...job, conclusion: result} : job)), 'failure');
  }
});

test('failure diagnostics identify runner cancellations and actual failed steps', async () => {
  const f = fixture(['src/a.pas'], () => [run('failure', 42)]);
  f.args.github.rest.actions.listJobsForWorkflowRun = () => {};
  f.args.github.paginate = async (_, args) => {
    assert.equal(args.run_id, 42);
    assert.equal(args.filter, 'latest');
    return [{name: 'Build for MacOS (ARM)', conclusion: 'cancelled', steps: []},
      {name: 'Build for Linux', conclusion: 'failure', steps: [{name: 'Compile', conclusion: 'failure'}]},
      {name: 'Build for Windows', conclusion: 'success', steps: []}];
  };
  await assert.rejects(waitForBuilds(f.args), error => {
    assert.match(error.message, /MacOS.*cancelled before any steps ran/);
    assert.match(error.message, /Linux: failure at Compile/);
    assert.doesNotMatch(error.message, /Windows: success/);
    return true;
  });
});

test('unavailable failure details cannot make a failed build pass', async () => {
  const f = fixture(['src/a.pas'], () => [run('failure')]);
  f.args.github.paginate = async () => { throw Error('API unavailable'); };
  await assert.rejects(waitForBuilds(f.args), /Required main.yml finished with failure/);
});

test('macOS keeps both architectures required and limits retries to CI', () => {
  const fs = require('node:fs');
  const path = require('node:path');
  const workflow = fs.readFileSync(path.join(__dirname, '../.github/workflows/platform-builds.yml'), 'utf8');
  assert.doesNotMatch(workflow, /macos-\d+-intel/);
  assert.match(workflow, /x86\) arch=x86_64; cpu=x86_64; target=10\.15/);
  assert.match(workflow, /--with-fpc-cpu-target="\$FPC_CPU"/);
  assert.match(workflow, /check-macos-targets\.py/);
  assert.match(workflow, /fail-fast: false\s+matrix:\s+arch: \[ARM, x86\]/);
  assert.match(workflow, /runs-on: .*mac_arm_runners\)\[0\]/);
  assert.match(workflow, /runs-on: .*mac_arm_runners\)\[1\]/);
  assert.match(workflow, /runs-on: .*mac_arm_runners\)\[2\]/);
  assert.match(workflow, /continue-on-error: .*inputs\.release-version == ''/);
  assert.match(workflow, /if: .*inputs\.release-version == ''/);
  assert.match(workflow, /if: .*needs\.mac_retry_plan\.outputs\.retry != '\[\]'/);
  assert.match(workflow, /arch: .*fromJSON\(needs\.mac_final_retry_plan\.outputs\.retry\)/);
  const candidate = fs.readFileSync(path.join(__dirname, '../.github/workflows/candidate-validation.yml'), 'utf8');
  assert(candidate.includes("'Build for MacOS (ARM)'") && candidate.includes("'Build for MacOS (x86)'"));
});

test('macOS CI rotates the three distinct ARM runners and pins releases', async () => {
  const fs = require('node:fs');
  const path = require('node:path');
  const vm = require('node:vm');
  const workflow = fs.readFileSync(path.join(__dirname, '../.github/workflows/platform-builds.yml'), 'utf8');
  const script = workflow.split('          script: |\n')[1].split('\n  build_windows:')[0];
  async function order(run, attempt, release = '') {
    const outputs = {};
    const sha = 'a'.repeat(40);
    await vm.runInNewContext(`(async () => {${script}\n})()`, {
      context: release ? {eventName: 'workflow_dispatch', sha, ref: 'refs/heads/main',
        payload: {repository: {default_branch: 'main'}}} : {eventName: 'pull_request', sha},
      process: {env: {BUILD_REF: sha, RELEASE_VERSION: release,
        GITHUB_RUN_NUMBER: String(run), GITHUB_RUN_ATTEMPT: String(attempt)}},
      core: {setOutput: (name, value) => { outputs[name] = value; }},
    });
    return JSON.parse(outputs.mac_arm_runners);
  }
  assert.deepEqual(await order(1, 1), ['macos-15', 'macos-26', 'xcode-27']);
  assert.deepEqual(await order(2, 1), ['macos-26', 'xcode-27', 'macos-15']);
  assert.deepEqual(await order(3, 1), ['xcode-27', 'macos-15', 'macos-26']);
  assert.deepEqual(await order(1, 2), await order(2, 1));
  assert.deepEqual(await order(2, 2, '2026.11.0'), await order(1, 1));
});

test('macOS fallback accepts startup failures and rejects checkout and build failures', async () => {
  const fs = require('node:fs');
  const path = require('node:path');
  const vm = require('node:vm');
  const text = fs.readFileSync(path.join(__dirname, '../.github/workflows/platform-builds.yml'), 'utf8');
  const script = text.split('          script: &check_mac_startup |\n')[1].split('\n\n  build_mac_retry:')[0];
  const job = (conclusion, steps, arch = 'ARM') => ({name: `Platforms / Build for MacOS (${arch})`, status: 'completed', conclusion, steps});
  const step = (name, conclusion) => ({name, conclusion});
  const setup = step('Set up job', 'success');
  async function retry(...jobs) {
    const intel = job('success', [step('Record successful build', 'success')], 'x86');
    const github = {paginate: async () => [...jobs, intel], rest: {actions: {listJobsForWorkflowRun() {}}}};
    return Array.from(await vm.runInNewContext(`(async () => {${script}\n})()`, {github, context: {repo: {}, runId: 1}, process: {env: {}}}));
  }
  assert.deepEqual(await retry(job('success', [setup, step('Record successful build', 'success')])), []);
  assert.deepEqual(await retry(job('failure', [])), ['ARM']);
  assert.deepEqual(await retry(job('cancelled', [])), ['ARM']);
  assert.deepEqual(await retry(job('success', [step('Set up job', 'failure'), step('Checkout Repository', 'skipped')])), ['ARM']);
  for (const failure of [job('success', []), job('cancelled', [setup]),
    job('failure', [setup, step('Checkout Repository', 'failure')]), job('success', [setup, step('Build', 'failure')])]) {
    await assert.rejects(retry(failure), /no confirmed startup failure/);
  }
  await assert.rejects(retry({...job(null, []), status: 'queued'}), /Incomplete or ambiguous/);
  await assert.rejects(retry(job('failure', []), job('failure', [])), /Incomplete or ambiguous/);

  const retryJob = (conclusion, steps, arch = 'ARM') => ({
    ...job(conclusion, steps, arch), name: `Platforms / Retry MacOS (${arch})`,
  });
  async function finalRetry(arches, ...jobs) {
    const github = {paginate: async () => jobs, rest: {actions: {listJobsForWorkflowRun() {}}}};
    return Array.from(await vm.runInNewContext(`(async () => {${script}\n})()`, {
      github, context: {repo: {}, runId: 1}, process: {env: {RETRY_ARCHES: JSON.stringify(arches)}},
    }));
  }
  const armOk = retryJob('success', [setup, step('Record successful build', 'success')]);
  const intelCancelled = retryJob('cancelled', [], 'x86');
  assert.deepEqual(await finalRetry(['ARM'], retryJob('cancelled', [])), ['ARM']);
  assert.deepEqual(await finalRetry(['ARM'], armOk), []);
  assert.deepEqual(await finalRetry(['x86'], intelCancelled), ['x86']);
  assert.deepEqual(await finalRetry(['ARM', 'x86'], intelCancelled, armOk), ['x86']);
  await assert.rejects(finalRetry(['x86'], retryJob('failure', [setup, step('Build', 'failure')], 'x86')),
    /no confirmed startup failure/);
});

test('a successful retry can recover only the affected macOS check', async () => {
  const f = fixture(['src/a.pas'], () => [run('cancelled')]);
  const job = (name, conclusion = 'success') => ({name, conclusion,
    steps: conclusion === 'success' ? [{name: 'Record successful build', conclusion}] : []});
  const jobs = ['Resolve build source', 'Build for Windows', 'Build for Linux',
    'Build Ubuntu 22.04 package (amd64)', 'Check macOS build results', 'Build for MacOS (x86)', 'Retry MacOS (ARM)']
    .map(name => job(name));
  jobs.push(job('Build for MacOS (ARM)', 'cancelled'));
  f.args.github.rest.actions.listJobsForWorkflowRun = () => {};
  f.args.github.paginate = async () => jobs;
  await waitForBuilds(f.args);
  jobs.find(job => job.name === 'Build for MacOS (ARM)').steps.push({name: 'Build', conclusion: 'failure'});
  await assert.rejects(waitForBuilds(f.args), /MacOS.*failure at Build|MacOS.*at Build/);
  jobs.find(job => job.name === 'Build for MacOS (ARM)').steps.pop();
  const armRetry = jobs.find(job => job.name === 'Retry MacOS (ARM)');
  armRetry.conclusion = 'cancelled';
  armRetry.steps = [];
  jobs.push(job('Check macOS retry results'), job('Final retry MacOS (ARM)'));
  await waitForBuilds(f.args);
  armRetry.steps.push({name: 'Build', conclusion: 'failure'});
  await assert.rejects(waitForBuilds(f.args), /Retry MacOS.*at Build/);
  armRetry.steps.pop();
  const intel = jobs.find(job => job.name === 'Build for MacOS (x86)');
  intel.conclusion = 'cancelled';
  intel.steps = [];
  jobs.push(job('Retry MacOS (x86)', 'cancelled'));
  await assert.rejects(waitForBuilds(f.args), /Required main.yml finished/);
  jobs.push(job('Final retry MacOS (x86)'));
  await waitForBuilds(f.args);
  jobs.find(job => job.name === 'Build for Linux').conclusion = 'failure';
  await assert.rejects(waitForBuilds(f.args), /Linux: failure/);
});
