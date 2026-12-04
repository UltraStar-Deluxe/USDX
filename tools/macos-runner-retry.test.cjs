'use strict';
const test = require('node:test');
const assert = require('node:assert/strict');
const {recoverMacCapacity, dueAt} = require('./macos-runner-retry.cjs');

const now = Date.parse('2026-12-04T15:00:00Z');
const minute = 60_000;
const ago = minutes => new Date(now - minutes * minute).toISOString();
const repo = {owner: 'UltraStar-CE', repo: 'USCE'};
const sha = 'a'.repeat(40);
const merge = 'b'.repeat(40);
const pr = {number: 502, state: 'open', base: {ref: 'main'}, head: {repo: {id: 42}, ref: 'branch', sha}};
function metadata(number, tested = merge) {
  return {pull_requests: [{number, head: pr.head, base: pr.base}],
    referenced_workflows: [{path: `UltraStar-CE/USCE/.github/workflows/platform-builds.yml@${tested}`,
      ref: `refs/pull/${number}/merge`, sha: tested}],
    display_title: `PR #${number} @ ${tested} -> main`};
}
const run = {id: 47301100576, path: '.github/workflows/main.yml', event: 'pull_request',
  run_attempt: 2, status: 'completed', conclusion: 'failure', head_branch: 'branch', head_sha: sha,
  head_repository: {id: 42}, ...metadata(502), updated_at: ago(61), run_started_at: ago(80), created_at: ago(190)};
// GitHub's unassigned job and failure annotation in #502, run 47301100576.
const arm = {id: 144932598569, name: 'Platforms / Build for MacOS (ARM)', run_attempt: 2,
  status: 'completed', conclusion: 'cancelled', labels: ['macos-15'], runner_id: 0, runner_name: '', steps: []};
const intel = {...arm, id: 144932598576, name: 'Platforms / Build for MacOS (x86)'};
const note = {annotation_level: 'failure', message: 'The job was not acquired by Runner of type hosted even after multiple attempts'};
const whitespace = {name: 'Whitespace and bundled theme', status: 'completed', conclusion: 'success'};
const gate = {name: 'Check trailing whitespace', status: 'completed', conclusion: 'failure',
  steps: [{name: 'Require validation results', conclusion: 'failure'}]};
const waiting = {...whitespace, name: 'Waiting for native macOS'};
const classifier = {...whitespace, name: 'Identify native macOS allocation failure'};
const windows = {name: 'Platforms / Build for Windows', status: 'completed', conclusion: 'success', run_attempt: 1};
const platforms = [windows, ...['Select PR checks', 'Platforms / Resolve build source', 'Platforms / Build for Linux']
  .map(name => ({...windows, name}))];
const others = [...platforms, whitespace, gate];
const repository = {id: 42, default_branch: 'main'};
const push = {...run, id: 47359538700, event: 'push', head_branch: 'main', head_sha: sha,
  repository, head_repository: repository, pull_requests: [], referenced_workflows: [{
    path: `UltraStar-CE/USCE/.github/workflows/platform-builds.yml@${sha}`, sha, ref: 'refs/heads/main',
  }]};

function fixture({pulls = [pr], refreshed = pulls, jobs = [arm, ...others], runs = [run], newest = runs,
  annotations = [note], conflict, mainPush, latestPush = mainPush, mainTip = sha, latestTip = mainTip,
  comparisons = {}} = {}) {
  const retried = [];
  const lists = new Map();
  let pushCalls = 0, tipCalls = 0;
  const actions = {async listWorkflowRuns(args) {
    assert.deepEqual(args, {...repo, workflow_id: 'main.yml', event: 'push', branch: 'main', per_page: 1});
    const result = pushCalls++ ? latestPush : mainPush;
    return {data: {workflow_runs: result ? [result] : []}};
  }, listJobsForWorkflowRun() {},
    async reRunWorkflowFailedJobs(args) {
      if (args.run_id === conflict) throw Object.assign(new Error('Already rerun'), {status: 409});
      retried.push(args);
    }};
  const checks = {listAnnotations() {}};
  const pullsApi = {list() {}, async get({pull_number}) {return {data: refreshed.find(p => p.number === pull_number)};}};
  const repos = {
    async get() { return {data: repository}; },
    async getBranch(args) {
      assert.equal(args.branch, 'main');
      return {data: {commit: {sha: tipCalls++ ? latestTip : mainTip}}};
    },
    async compareCommitsWithBasehead({basehead}) {
      const data = comparisons[basehead];
      if (!data) throw Object.assign(new Error('Comparison unavailable'), {status: 404});
      return {data};
    },
  };
  const github = {rest: {actions, checks, repos, pulls: pullsApi}, async paginate(method, args) {
    if (method === pullsApi.list) return pulls;
    if (method === actions.listWorkflowRuns) {
      assert.equal(args.workflow_id, 'main.yml');
      assert.equal(args.event, 'pull_request');
      const count = lists.get(args.head_sha) || 0;
      lists.set(args.head_sha, count + 1);
      return count ? newest : runs;
    }
    if (method === actions.listJobsForWorkflowRun) {
      assert.equal(args.filter, 'latest');
      return jobs;
    }
    assert.equal(method, checks.listAnnotations);
    return annotations;
  }};
  return {github, repo, jobs, retried, async recover() {
    await recoverMacCapacity({github, context: {repo}, core: {info() {}, warning() {}}, now: () => now});
  }};
}

test('recover only the latest main push for the current trusted branch tip', async () => {
  // The actual failed main push had two unassigned macOS jobs and three green platform builds.
  const jobs = [arm, intel, ...platforms.filter(job => job.name.startsWith('Platforms /')),
    {...windows, name: 'Platforms / Build Ubuntu 22.04 package (amd64)'}];
  for (const pushJobs of [jobs, [...jobs, {...gate, conclusion: 'skipped'}]]) {
    const f = fixture({pulls: [], mainPush: push, jobs: pushJobs});
    await f.recover();
    assert.deepEqual(f.retried, [{...repo, run_id: push.id}]);
  }
  for (const change of [{mainTip: merge}, {latestTip: merge}, {latestPush: {...push, id: push.id + 1}},
    {latestPush: {...push, run_attempt: push.run_attempt + 1}},
    {mainPush: {...push, event: 'workflow_dispatch'}}, {mainPush: {...push, head_branch: 'candidate'}},
    {mainPush: {...push, repository: {id: 1}}}, {mainPush: {...push, head_repository: {id: 1}}},
    {mainPush: {...push, path: '.github/workflows/candidate-validation.yml'}},
    {mainPush: {...push, referenced_workflows: run.referenced_workflows}},
    {jobs: [...jobs, {...gate, conclusion: 'failure'}]}, {jobs: [arm, {...windows, conclusion: 'failure'}]}]) {
    const f = fixture({pulls: [], mainPush: push, jobs, ...change});
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
});

test('retry the original main run across verified documentation-only advances', async () => {
  const tip = 'c'.repeat(40);
  const file = {filename: 'doc/upstream/usdx-forks.json', status: 'modified'};
  const comparison = (to, parent, files = [file]) => ({status: 'ahead', base_commit: {sha},
    merge_base_commit: {sha}, commits: [{sha: to, parents: [{sha: parent}]}], files});
  const first = comparison(merge, sha);
  const second = comparison(tip, merge, [file, {filename: 'README.md', status: 'added'}]);
  const key = sha + '...' + tip;
  const comparisons = {[sha + '...' + merge]: first, [key]: second};
  const options = {mainPush: push, pulls: [], mainTip: tip, comparisons,
    jobs: [arm, ...platforms.filter(job => job.name.startsWith('Platforms /'))]};
  const f = fixture(options);
  await f.recover();
  assert.deepEqual(f.retried, [{...repo, run_id: push.id}]);
  for (const change of [{files: undefined}, {files: []}, {files: Array(300).fill(file)},
    {files: [{...file, filename: 'src/game.pas'}]}, {files: [{...file, status: 'renamed', previous_filename: 'src/a.pas'}]},
    {files: [{status: 'modified'}]}, {files: [{...file, status: 'renamed'}]}, {status: 'diverged'},
    {merge_base_commit: {sha: merge}}, {commits: [{sha: merge}]}]) {
    const f = fixture({...options, comparisons: {...comparisons, [key]: {...second, ...change}}});
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
  for (const change of [{latestTip: merge}, {comparisons: {}},
    {comparisons: {...comparisons, [sha + '...' + merge]: {...first, files: [{...file, filename: 'src/game.pas'}]}}}]) {
    const f = fixture({...options, ...change});
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
  const chain = {};
  let prev = sha;
  for (let n = 1; n <= 11; n++) {
    const tip = n.toString(16).padStart(40, '0');
    chain[sha + '...' + tip] = comparison(tip, prev);
    prev = tip;
    if (n < 10) continue;
    const f = fixture({...options, comparisons: chain, mainTip: tip});
    await f.recover();
    assert.equal(f.retried.length, n === 10 ? 1 : 0);
  }
});

test('one atomic rerun recovers native Mac capacity and repeats the dependent gate', async () => {
  for (const jobs of [[arm, ...others], [arm, intel, ...others],
    [arm, ...platforms, whitespace, {...gate, conclusion: 'skipped', steps: []}],
    [arm, ...platforms, whitespace, classifier, waiting]]) {
    const f = fixture({jobs});
    await f.recover();
    assert.deepEqual(f.retried, [{...repo, run_id: run.id}]);
  }
});

test('a provider-cancelled run needs both recorded Mac evidence and valid sibling checks', async () => {
  const jobs = [arm, ...platforms, whitespace, classifier, waiting];
  const runs = [{...run, conclusion: 'cancelled', created_at: ago(2 * 1440)}];
  for (const change of [{annotations: []}, {jobs: [arm, ...platforms, whitespace, waiting]},
    {jobs: [...jobs, gate]}, {jobs: [...jobs, {...whitespace, name: 'Automation', conclusion: 'failure'}]},
    {jobs: [arm, ...platforms, gate, {...whitespace, conclusion: 'failure'}]},
    {jobs: [arm, ...platforms, whitespace, {...gate, steps: [...gate.steps, {name: 'other', conclusion: 'failure'}]}]}]) {
    const f = fixture({jobs, runs, ...change});
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
  const f = fixture({jobs, runs});
  await f.recover();
  assert.deepEqual(f.retried, [{...repo, run_id: run.id}]);
});

test('capacity retries back off and respect the 30-day and 50-rerun GitHub limits', () => {
  for (const [attempt, delay] of [[1, 30], [2, 60], [3, 120], [7, 1440], [50, 1440]]) {
    const r = {...run, run_attempt: attempt, run_started_at: ago(delay + 20), created_at: ago(delay + 100)};
    assert.equal(dueAt({...r, updated_at: ago(delay)}, now), now);
    assert.equal(dueAt({...r, updated_at: ago(delay - 1)}, now), undefined);
  }
  for (const patch of [{created_at: ago(30 * 1440)}, {run_attempt: 51}, {run_attempt: 0},
    {status: 'in_progress'}, {conclusion: 'timed_out'}, {conclusion: 'success'}, {updated_at: null},
    {run_started_at: null}, {run_started_at: 'invalid'}, {created_at: 'invalid'}, {run_started_at: ago(60)},
    {run_started_at: ago(191)}, {updated_at: ago(-1)}]) {
    assert.equal(dueAt({...run, ...patch}, now), undefined);
  }
});

test('a 17-minute allocation failure waits until 50 minutes after this attempt started', () => {
  const r = {...run, run_attempt: 1, created_at: ago(50), run_started_at: ago(50), updated_at: ago(33)};
  assert.equal(dueAt(r, now - 1), undefined);
  assert.equal(dueAt(r, now), now);
});

test('leave queued and running builds alone even after a day', async () => {
  for (const age of [51, 24 * 60 + 1]) {
    for (const status of ['queued', 'in_progress']) {
      const live = {...run, status, conclusion: null, created_at: ago(age + 60), run_started_at: ago(age), updated_at: ago(age - 1)};
      const f = fixture({runs: [live]});
      await f.recover();
      assert.deepEqual(f.retried, []);
    }
  }
});

test('bind to the original PR, source and base ref and never rerun a superseded Build', async () => {
  const f = fixture({refreshed: [{...pr, merge_commit_sha: 'c'.repeat(40)}]});
  await f.recover();
  assert.equal(f.retried.length, 1, 'main can advance while GitHub retains the original merge commit');
  for (const patch of [{head_sha: merge}, {head_branch: 'other'}, {head_repository: {id: 1}},
    {display_title: `PR #87 @ ${merge} -> main`}, {display_title: `PR #502 @ ${merge} -> other`},
    {pull_requests: [{number: 99, base: {ref: 'main'}}]},
    {event: 'workflow_dispatch'}, {path: '.github/workflows/candidate-validation.yml'}]) {
    const f = fixture({runs: [{...run, ...patch}]});
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
  for (const options of [{refreshed: [{...pr, state: 'closed'}]}, {refreshed: [{...pr, base: {ref: 'other'}}]},
    {refreshed: [{...pr, head: {...pr.head, sha: merge}}]},
    {newest: [run, {...run, id: run.id + 1, display_title: `PR #502 @ ${sha} -> main`, status: 'in_progress'}]},
    {newest: [{...run, run_attempt: 3}]}]) {
    const f = fixture(options);
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
});

test('the oldest due jobs get the available batch even if someone manually reruns the first one', async () => {
  const pulls = [1, 2, 3, 4, 5].map(n => ({...pr, number: n}));
  const runs = pulls.map(p => ({...run, ...metadata(p.number), id: p.number,
    updated_at: ago(60 + p.number)}));
  const f = fixture({pulls, runs, conflict: 5});
  await f.recover();
  assert.deepEqual(f.retried.map(r => r.run_id), [4, 3, 2]);
});

test('a newer ambiguous or malformed same-head run blocks recovery of an older run', async () => {
  const other = metadata(87);
  for (const patch of [
    {display_title: 'arbitrary text'}, {display_title: other.display_title},
    {head_repository: null}, {head_branch: null},
    {display_title: `PR #502 @ ${sha} -> main`},
    {pull_requests: [], referenced_workflows: []},
    {referenced_workflows: other.referenced_workflows},
    {referenced_workflows: [...run.referenced_workflows, ...other.referenced_workflows]},
    {pull_requests: [], referenced_workflows: [{...run.referenced_workflows[0], path: 'elsewhere@' + merge}]},
    {pull_requests: [{number: 502, base: {ref: 'different'}, head: pr.head}]}
  ]) {
    const f = fixture({newest: [run, {...run, id: run.id + 1, ...patch}]});
    await f.recover();
    assert.deepEqual(f.retried, []);
  }
});

test('GitHub merge refs distinguish two PRs sharing a head even with empty PR links and a misleading title', async () => {
  const ours = {...run, pull_requests: []};
  const other = {...run, ...metadata(87), id: run.id + 1, pull_requests: [], display_title: run.display_title};
  const f = fixture({runs: [ours, other]});
  await f.recover();
  assert.deepEqual(f.retried, [{...repo, run_id: ours.id}]);
});
