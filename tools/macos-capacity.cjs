'use strict';

const prefix = 'Platforms / ';
const arm = prefix + 'Build for MacOS (ARM)';
const intel = prefix + 'Build for MacOS (x86)';
const acquisition = 'The job was not acquired by Runner of type hosted even after multiple attempts';

async function onlyMacCapacityFailed({github, repo, jobs}) {
  const platforms = jobs.filter(job => job.name.startsWith(prefix));
  const named = new Map(platforms.map(job => [job.name, job]));
  if (named.size !== platforms.length || !named.has(arm) || platforms.some(job => job.status !== 'completed')) return false;
  for (const name of ['Resolve build source', 'Build for Windows', 'Build for Linux']) {
    if (named.get(prefix + name)?.conclusion !== 'success') return false;
  }
  const macs = [named.get(arm), named.get(intel)].filter(Boolean);
  if (macs.some(job => !['cancelled', 'success'].includes(job.conclusion))) return false;
  const failed = platforms.filter(job => !['success', 'skipped'].includes(job.conclusion));
  if (!failed.length || failed.some(job => !macs.includes(job) ||
      !Number.isSafeInteger(job.id) || job.id <= 0 || job.runner_id !== 0 || job.runner_name !== '' ||
      job.labels?.length !== 1 || !['macos-15', 'macos-26', 'xcode-27'].includes(job.labels[0]) || !Array.isArray(job.steps) || job.steps.length !== 0)) return false;
  for (const job of failed) {
    const notes = await github.paginate(github.rest.checks.listAnnotations,
      {...repo, check_run_id: job.id, per_page: 100});
    const errors = notes.filter(note => note.annotation_level === 'failure');
    if (!errors.length || errors.some(note => note.message !== acquisition)) return false;
  }
  return true;
}

async function runMacCapacityFailed({github, repo, run_id, run_attempt}) {
  const {data} = await github.rest.actions.getWorkflowRun({...repo, run_id});
  if (data.id !== run_id || data.run_attempt !== run_attempt) return false;
  // Keep successful jobs retained from previous attempts after a failed-jobs rerun.
  const jobs = await github.paginate(github.rest.actions.listJobsForWorkflowRun,
    {...repo, run_id, filter: 'latest', per_page: 100});
  return onlyMacCapacityFailed({github, repo, jobs});
}

module.exports = {onlyMacCapacityFailed, runMacCapacityFailed};
