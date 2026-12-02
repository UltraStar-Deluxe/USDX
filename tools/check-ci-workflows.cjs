'use strict';
const fs = require('node:fs');
const path = require('node:path');
const assert = require('node:assert/strict');
const scope = require('./ci-build-paths.json');
const root = path.resolve(__dirname, '..');
for (const [file, kind, count] of [['main.yml', 'build', 2], ['usce-automation-check.yml', 'automation', 1]]) {
  const text = fs.readFileSync(path.join(root, '.github/workflows', file), 'utf8');
  const blocks = [...text.matchAll(new RegExp(`# ci-${kind}-paths:start\\n([\\s\\S]*?)\\s*# ci-${kind}-paths:end`, 'g'))];
  assert.equal(blocks.length, count, `${file}: missing path filters`);
  for (const block of blocks) {
    const patterns = block[1].split('\n').map(line => line.trim()).filter(Boolean)
      .map(line => JSON.parse(line.replace(/^-\s*/, '')));
    assert.deepEqual(patterns, scope[kind], `${file}: path filters differ from the merge gate`);
  }
}
const workflow = name => fs.readFileSync(path.join(root, '.github/workflows', name), 'utf8');
assert(!workflow('main.yml').includes('workflow_dispatch:'), 'Normal builds must not expose manual-only jobs');
assert(!workflow('main.yml').includes('schedule:'), 'Unchanged code must not receive daily rebuilds');
assert(!workflow('usce-agents.yml').includes('pull_request_target:'), 'Optional API jobs must not run on PRs');
assert(!workflow('candidate-validation.yml').includes('pull_request:'), 'Candidate validation is manual only');
assert(workflow('candidate-validation.yml').includes('use-caches: false'), 'Candidates must not use shared caches');
assert(workflow('platform-builds.yml').includes("process.env.USE_CACHES !== 'false'"), 'Candidate cache isolation guard missing');
assert(workflow('platform-builds.yml').includes("context.ref !== 'refs/tags/ci-validation-v4'"), 'Protected candidate tag guard missing');
const videoTriggers = /^on:\n  workflow_call:\n  pull_request:\n    types: \[opened, synchronize, reopened, ready_for_review\]\n    paths:\n((?:      - "[^"\n]+"\n)+)\npermissions:/m.exec(workflow('video.yml'));
assert(videoTriggers, 'Video validation must run on filtered PRs and by reusable workflow call');
const videoPaths = [...videoTriggers[1].matchAll(/"([^"]+)"/g)].map(([, pattern]) => pattern);
const {selected} = require('./usce-ci.cjs');
for (const file of ['src/media/UVideo_MPV.pas', 'src/base/URenderer_OpenGL.pas',
  'test/VideoSmoke.inc', 'test/run-video-smoke.py', '.github/workflows/video.yml']) {
  assert(selected(file, videoPaths), `Video validation must run for ${file}`);
}
for (const file of ['src/base/UParty.pas', 'game/languages/English.ini', 'README.md']) {
  assert(!selected(file, videoPaths), `Video validation must skip unrelated changes to ${file}`);
}
assert.match(workflow('release-candidate.yml'), /  video:\n    needs: plan\n    if: needs\.plan\.outputs\.version != ''\n    uses: \.\/\.github\/workflows\/video\.yml/, 'Release candidates must validate both video backends');
assert.match(workflow('release-candidate.yml'), /  draft:\n    needs: \[plan, build, video\]/, 'A release draft must wait for video validation');
assert.match(workflow('platform-builds.yml'), /  build_deb:\n    needs: resolve\n    if: inputs\.release-version != ''/, 'Ubuntu packages must build for releases only');
for (const [file, job] of [['upstream-tracking.yml', 'track'], ['usce-agents.yml', 'publish']]) {
  assert(workflow(file).includes('  ' + job + ':\n    concurrency:\n      group: usce-pr-publication\n      cancel-in-progress: false\n      queue: max'), `${file}: bot publishers must share the publication lock`);
}
assert(!fs.existsSync(path.join(root, '.github/workflows/pr-cap.yml')), 'PR submissions must not be capped');
console.log('Workflow filters, required validation and candidate isolation agree.');
