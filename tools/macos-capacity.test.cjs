'use strict';
const test = require('node:test');
const assert = require('node:assert/strict');
const {runMacCapacityFailed} = require('./macos-capacity.cjs');

const repo = {owner: 'UltraStar-CE', repo: 'USCE'};
const run_id = 47365495049, run_attempt = 2;
const run = {id: run_id, run_attempt};
const acquisition = {annotation_level: 'failure', message: 'The job was not acquired by Runner of type hosted even after multiple attempts'};
const arm = {id: 145154153412, name: 'Platforms / Build for MacOS (ARM)', conclusion: 'cancelled',
  status: 'completed', labels: ['macos-15'], runner_id: 0, runner_name: '', steps: []};
const intel = {...arm, id: 145133119202, name: 'Platforms / Build for MacOS (x86)'};
const other = ['Resolve build source', 'Build for Windows', 'Build for Linux'].map(name =>
  ({name: 'Platforms / ' + name, status: 'completed', conclusion: 'success', run_attempt: 1}));

async function classify({jobs = [arm, ...other], notes = [acquisition], data = run} = {}) {
  const actions = {listJobsForWorkflowRun() {}, async getWorkflowRun(args) {
    assert.deepEqual(args, {...repo, run_id});
    return {data};
  }};
  const checks = {listAnnotations() {}};
  const github = {rest: {actions, checks}, async paginate(method, args) {
    if (method === actions.listJobsForWorkflowRun) {
      assert.deepEqual(args, {...repo, run_id, filter: 'latest', per_page: 100});
      return jobs;
    }
    assert.equal(method, checks.listAnnotations);
    assert.ok([arm.id, intel.id].includes(args.check_run_id));
    if (notes instanceof Error) throw notes;
    return notes;
  }};
  return runMacCapacityFailed({github, repo, run_id, run_attempt});
}

test('only unassigned native Macs qualify when the other platform builds succeeded', async () => {
  for (const macs of [[arm], [{...arm, labels: ['macos-26']}], [{...arm, labels: ['xcode-27']}], [arm, intel], [{...arm, conclusion: 'success'}, intel]]) {
    assert.equal(await classify({jobs: [...macs, ...other, {name: 'Still classifying', status: 'in_progress'}]}), true);
  }
  for (const job of [{runner_id: 9}, {runner_name: 'Runner'}, {steps: undefined}, {steps: [{name: 'Checkout'}]},
    {status: 'queued'}, {labels: ['macos-latest']}, {conclusion: 'failure'}, {conclusion: 'skipped'}]) {
    assert.equal(await classify({jobs: [{...arm, ...job}, ...other]}), false);
  }
  for (const jobs of [[...other], [arm, arm, ...other], [arm, ...other.slice(1)],
    [arm, ...other, {name: 'Platforms / another job', status: 'completed', conclusion: 'failure'}]]) {
    assert.equal(await classify({jobs}), false);
  }
  for (const notes of [[], [{...acquisition, annotation_level: 'notice'}], [acquisition, {...acquisition, message: 'Other error'}]]) {
    assert.equal(await classify({notes}), false);
  }
  await assert.rejects(classify({notes: new Error('API unavailable')}), /API unavailable/);
});

test('classifier binds to the exact run and attempt', async () => {
  for (const data of [{...run, id: run_id + 1}, {...run, run_attempt: 3}]) {
    assert.equal(await classify({data}), false);
  }
});
