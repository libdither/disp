import assert from 'node:assert/strict'
import { test } from 'node:test'
import { decodeShared, encodeShared } from '../src/lib/disp/share.ts'
import { decodeWorkspace, encodeWorkspace, sharedFiles } from '../src/lib/playground/workspace-share.ts'

test('share follows transitive imports once and leaves unrelated private tabs alone', async () => {
  const doc = 'open use raw "../prelude.disp"\nopen use raw "./sub/helper.disp"\n// use "private.disp"'
  const files = {
    '/lib/tests/main.disp': 'old',
    '/lib/tests/sub/helper.disp': 'open use "../common.disp"\n/* use "../private.disp" */',
    '/lib/tests/common.disp': 'open use "./main.disp"',
    '/lib/tests/private.disp': 'private'
  }
  const group = sharedFiles('/lib/tests/main.disp', doc, files)
  assert.deepEqual(group.map(([name]) => name), ['main.disp', 'sub/helper.disp', 'common.disp'])
  assert.equal(group[0][1], doc)
  const hash = await encodeWorkspace(group)
  const loaded = await decodeWorkspace(hash, { '/lib/share-1/common.disp': 'my edits' })
  assert.deepEqual(loaded, group.map(([name, source]) => ['/lib/share-2/' + name, source]))
  const restored = Object.fromEntries(loaded!)
  assert.deepEqual(sharedFiles(loaded![0][0], doc, restored), group)
})

test('share preserves the existing single-buffer URL format', async () => {
  const text = 'test 2 = 2\n'
  assert.equal(await decodeShared(await encodeWorkspace([['demo.disp', text]])), text)
  const unfinished = '/* work in progress'
  assert.deepEqual(sharedFiles('/lib/tests/draft.disp', unfinished, {}), [['draft.disp', unfinished]])
})

test('malformed or ambiguous workspaces cannot write into other directories', async () => {
  for (const files of [null, [], [['/lib/std.disp', '']], [['../std.disp', '']], [['x.disp', 7]], [['x.disp', 'a'], ['x.disp', 'b']]]) {
    const hash = 'w' + await encodeShared(JSON.stringify(files))
    assert.equal(await decodeWorkspace(hash, {}), null)
  }
})
