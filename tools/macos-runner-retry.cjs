'use strict';

const {onlyMacCapacityFailed} = require('./macos-capacity.cjs');
const minute = 60_000;
const day = 24 * 60 * minute;
const gate = 'Check trailing whitespace';
const waiting = 'Waiting for native macOS';
const classifier = 'Identify native macOS allocation failure';

function requiredGateBlocked(job) {
  if (job.conclusion === 'skipped') return true;
  if (job.conclusion !== 'failure' || !Array.isArray(job.steps)) return false;
  const unsuccessful = job.steps.filter(step => !['success', 'skipped'].includes(step.conclusion));
  return unsuccessful.length === 1 && unsuccessful[0].conclusion === 'failure' &&
    unsuccessful[0].name === 'Require validation results';
}

async function retryableRun({github, repo, jobs, event}) {
  if (!await onlyMacCapacityFailed({github, repo, jobs})) return false;
  const other = jobs.filter(job => !job.name.startsWith('Platforms / '));
  if (other.some(job => job.status !== 'completed')) return false;
  const named = name => other.filter(job => job.name === name);
  if (event === 'pull_request') {
    for (const name of ['Select PR checks', 'Whitespace and bundled theme']) {
      if (named(name).length !== 1 || named(name)[0].conclusion !== 'success') return false;
    }
    if (named(waiting).length) {
      if (named(waiting).length !== 1 || named(waiting)[0].conclusion !== 'success' || named(gate).length ||
          named(classifier).length !== 1 || named(classifier)[0].conclusion !== 'success') return false;
    } else if (named(gate).length !== 1 || !requiredGateBlocked(named(gate)[0])) return false;
  } else if (event !== 'push' || named(gate).some(job => job.conclusion !== 'skipped')) return false;
  return other.every(job => job.name === gate || ['skipped', 'success'].includes(job.conclusion));
}

async function docsOnlyAdvance({github, repo}, built, tip) {
  // Check each first-parent state: a code change followed by a revert can disappear
  // from the overall diff. Bound the work on a long run of documentation updates.
  for (let i = 0; i < 10 && /^[a-f0-9]{40}$/.test(tip); i++) {
    const {data} = await github.rest.repos.compareCommitsWithBasehead({...repo, basehead: `${built}...${tip}`});
    const head = data.commits?.at(-1); // Without pagination GitHub always includes the tip last.
    if (data.status !== 'ahead' || data.base_commit?.sha !== built || data.merge_base_commit?.sha !== built ||
        head?.sha !== tip || !Array.isArray(data.files) || !data.files.length || data.files.length >= 300 ||
        !data.files.every(f => ['added', 'modified', 'removed'].includes(f.status) && !f.previous_filename &&
          typeof f.filename === 'string' && (/^doc\/.+/.test(f.filename) || /\.(?:md|MD|rst)$/.test(f.filename)))) return false;
    tip = head.parents?.[0]?.sha;
    if (tip === built) return true;
  }
  return false;
}

async function latestMainPush({github, repo, core}, repository, now) {
  if (repository?.default_branch !== 'main' || !Number.isSafeInteger(repository.id)) return;
  const {data} = await github.rest.actions.listWorkflowRuns({...repo, workflow_id: 'main.yml',
    event: 'push', branch: 'main', per_page: 1});
  const run = data.workflow_runs[0];
  if (dueAt(run, now) === undefined || run.event !== 'push' || run.path !== '.github/workflows/main.yml' || run.head_branch !== 'main' ||
      !/^[a-f0-9]{40}$/.test(run.head_sha) || run.repository?.id !== repository.id || run.head_repository?.id !== repository.id) return;
  // GitHub records the exact source revision of every called reusable workflow.
  const prefix = `${repo.owner}/${repo.repo}/.github/workflows/platform-builds.yml@`;
  const builds = (run.referenced_workflows || []).filter(w => w.path?.startsWith(prefix));
  if (builds.length !== 1 || builds[0].ref !== 'refs/heads/main' || builds[0].sha !== run.head_sha ||
      builds[0].path !== prefix + run.head_sha) return;
  const getTip = async () => (await github.rest.repos.getBranch({...repo, branch: 'main'})).data.commit.sha;
  const tip = await getTip();
  if (tip === run.head_sha) return run;
  try {
    if (await docsOnlyAdvance({github, repo}, run.head_sha, tip) && await getTip() === tip) return run;
  } catch (error) {
    core.warning(`Could not verify documentation-only changes on main: ${error.message}`);
  }
}

async function latestBuild({github, repo}, pr) {
  if (pr.state !== 'open' || !pr.base?.ref || !pr.head.repo?.id || !/^[a-f0-9]{40}$/.test(pr.head.sha)) return;
  const runs = await github.paginate(github.rest.actions.listWorkflowRuns, {...repo, workflow_id: 'main.yml',
    event: 'pull_request', head_sha: pr.head.sha, per_page: 100});
  const platformPath = `${repo.owner}/${repo.repo}/.github/workflows/platform-builds.yml@`;
  for (const run of runs.sort((a, b) => b.id - a.id)) {
    if (run.head_repository?.id && run.head_repository.id !== pr.head.repo.id) continue;
    if (run.head_branch && run.head_branch !== pr.head.ref) continue;
    if (!run.head_repository?.id || !run.head_branch || run.head_sha !== pr.head.sha ||
      run.path !== '.github/workflows/main.yml' || run.event !== 'pull_request') return;
    const links = run.pull_requests || [];
    const platforms = (run.referenced_workflows || []).filter(w => w.path?.startsWith(platformPath));
    const numbers = [...links.map(link => link.number),
      ...platforms.map(w => Number(/^refs\/pull\/(\d+)\/merge$/.exec(w.ref)?.[1]))];
    const [number] = numbers;
    if (!Number.isSafeInteger(number) || number <= 0 || numbers.some(n => n !== number)) return;
    if (number !== pr.number) continue;
    // The title is supplied by the PR workflow. Identify the latest run using GitHub's
    // metadata first; never fall back to an older run if the latest cannot be verified.
    if (platforms.length !== 1) return;
    if (links.some(link => link.base?.ref !== pr.base.ref || link.head?.sha !== pr.head.sha ||
      link.head?.repo?.id !== pr.head.repo.id || link.head?.ref !== pr.head.ref)) return;
    const {sha, path} = platforms[0];
    if (/^[a-f0-9]{40}$/.test(sha) && path === platformPath + sha &&
      run.display_title === `PR #${pr.number} @ ${sha} -> ${pr.base.ref}`) return run;
    return;
  }
}

function dueAt(run, now) {
  if (run?.status !== 'completed' || !['failure', 'cancelled'].includes(run.conclusion) || !Number.isInteger(run.run_attempt) ||
      run.run_attempt < 1 || run.run_attempt > 50) return;
  const [created, started, updated] = [run.created_at, run.run_started_at, run.updated_at]
    .map(value => typeof value === 'string' ? Date.parse(value) : NaN);
  if (!(created <= started && started <= updated && updated <= now && now < created + 30 * day)) return;
  const delay = Math.min(30 * minute * 2 ** (run.run_attempt - 1), day);
  const due = Math.max(started + 50 * minute, updated + delay);
  if (due <= now) return due;
}

async function recoverMacCapacity({github, context, core, now = Date.now}) {
  const repo = context.repo;
  const api = {github, repo, core};
  const pulls = await github.paginate(github.rest.pulls.list, {...repo, state: 'open', per_page: 100});
  const due = [];
  for (const pr of pulls) {
    const run = await latestBuild(api, pr);
    const time = dueAt(run, now());
    if (time !== undefined) due.push({pr, run, time});
  }
  const {data: repository} = await github.rest.repos.get(repo);
  const main = await latestMainPush(api, repository, now());
  const mainTime = dueAt(main, now());
  if (mainTime !== undefined) due.push({run: main, time: mainTime});
  due.sort((a, b) => a.time - b.time || a.run.id - b.run.id);

  let retries = 0;
  for (const {pr, run} of due) {
    const target = pr ? `PR #${pr.number}` : 'main';
    try {
      // Include successful jobs retained from earlier attempts when only failed jobs were rerun.
      const jobs = await github.paginate(github.rest.actions.listJobsForWorkflowRun,
        {...repo, run_id: run.id, filter: 'latest', per_page: 100});
      if (!await retryableRun({...api, jobs, event: run.event})) continue;
      const latest = pr ? await latestBuild(api, (await github.rest.pulls.get({...repo, pull_number: pr.number})).data)
        : await latestMainPush(api, repository, now());
      if (latest?.id !== run.id || latest.run_attempt !== run.run_attempt || dueAt(latest, now()) === undefined) continue;
      await github.rest.actions.reRunWorkflowFailedJobs({...repo, run_id: run.id});
    } catch (error) {
      // The PR/run may disappear, or someone may rerun it first.
      if (![404, 409, 422].includes(error.status)) throw error;
      core.warning(`Skipped ${target}, run ${run.id}: ${error.message}`);
      continue;
    }
    core.info(`Retried unassigned native macOS build for ${target}, run ${run.id}, after attempt ${run.run_attempt}.`);
    if (++retries === 3) break;
  }
}

module.exports = {recoverMacCapacity, dueAt};
