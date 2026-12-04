'use strict';
const fs = require('node:fs');
const path = require('node:path');
const assert = require('node:assert/strict');
const scope = require('./ci-build-paths.json');
const root = path.resolve(__dirname, '..');
const workflow = name => fs.readFileSync(path.join(root, '.github/workflows', name), 'utf8');
const build = workflow('main.yml');
const push = /^  push:\n([\s\S]*?)^  pull_request:/m.exec(build)[1];
const patterns = [...push.matchAll(/^      - "([^"\n]+)"$/gm)].map(([, pattern]) => pattern);
assert.deepEqual(patterns, scope.build, 'Main branch push filters differ from PR build scope');
assert.match(build, /^  pull_request:\n    types: \[opened, synchronize, reopened, ready_for_review\]\npermissions:/m,
  'Every PR must reach the required gate, regardless of changed paths');
assert(build.includes("format('PR #{0} @ {1} -> {2}', github.event.number, github.sha, github.base_ref)"),
  'Native runner recovery needs the original PR merge revision and base');
assert.match(build, /  platforms:\n    needs: scope\n    if: .*github\.event_name == 'push' \|\| needs\.scope\.outputs\.platforms == 'true'/,
  'Platform builds must cover selected PRs and ordinary pushes to main');
assert.match(workflow('usce-automation-check.yml'), /^on:\n  workflow_call:\npermissions:/m,
  'Automation checks must run through the same PR gate');
assert(!workflow('main.yml').includes('workflow_dispatch:'), 'Normal builds must not expose manual-only jobs');
assert(!workflow('main.yml').includes('schedule:'), 'Unchanged code must not receive daily rebuilds');
for (const file of ['main.yml', 'linux-arm.yml', 'candidate-validation.yml', 'release-candidate.yml']) {
  assert.match(workflow(file), /^concurrency:\n  group: [^\n]+\n  cancel-in-progress: false\n  queue: max\n/m,
    `${file}: keep running validation and queue pending runs`);
}
assert(!workflow('usce-agents.yml').includes('pull_request_target:'), 'Optional API jobs must not run on PRs');
assert(!workflow('candidate-validation.yml').includes('pull_request:'), 'Candidate validation is manual only');
assert(workflow('candidate-validation.yml').includes('use-caches: false'), 'Candidates must not use shared caches');
assert(workflow('platform-builds.yml').includes("process.env.USE_CACHES !== 'false'"), 'Candidate cache isolation guard missing');
assert(workflow('platform-builds.yml').includes("context.ref !== 'refs/tags/ci-validation-v5'"), 'Protected candidate tag guard missing');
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
