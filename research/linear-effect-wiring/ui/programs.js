import { arity, checkLinearity, children, dagger, isReversible } from '../core/graph.js'
import { LEAF, Fork, bitsToTree, treeToBits, nat, asNat } from '../core/tree.js'
import { byId } from '../presets/index.js'
import { printSurface } from '../core/disp_codec.js'
import { $, esc, hash, word } from './shared.js'
import { reflectionGraph } from './canvas.js'

export const pack = (xs) => (xs.length ? xs.reduceRight((r, l) => Fork(l, r)) : LEAF)
export function unpack(t, count) {
  const xs = []
  for (let i = 1; i < count; i++) {
    if (!t?.l) return
    xs.push(t.l)
    t = t.r
  }
  if (count) xs.push(t)
  return xs
}

export function defaults(item) {
  const n = arity(item.graph)[0]
  if (item.defaultInputs?.length === n) return item.defaultInputs
  const known = Object.values(byId).find((p) => hash(p.graph) === hash(item.graph))
  return known?.defaultInputs ?? Array.from({ length: n }, () => LEAF)
}

export function programCatalog(custom, shelf) {
  const entries = []
  function add(group, id, name, graph, defaultInputs) {
    entries.push({ group, id, name, graph, defaultInputs })
  }
  for (const item of custom)
    add('Saved graphs', 'saved:' + item.id, item.name, item.graph, item.defaultInputs)
  for (const p of Object.values(byId)) add('Presets', p.id, p.name, p.graph, p.defaultInputs)
  for (const [key, n] of shelf) {
    if (!entries.some((p) => p.name === n.name && hash(p.graph) === key))
      add('Box shelf', 'box:' + key, n.name || 'Box', n.graph, n.defaultInputs)
  }
  return entries
}

// The inverter intentionally returns bare code. Decorate only matching output, retaining its wires.
const inverseLabels = new WeakMap()
export function labelInverse(result, original) {
  const cached = inverseLabels.get(result)
  if (cached?.original === original) return cached.graph
  if (!isReversible(original)) return result
  const reference = dagger(original)
  if (hash(reference) !== hash(result)) return result
  function annotate(g, template) {
    const nodes = g.nodes.map((n, i) => {
      const desc = template.nodes[i]
      const node = { ...n }
      if (desc.name) {
        const forward = byId[desc.name]?.graph
        const changed = forward && hash(forward) !== hash(n.graph)
        const inverse = changed && Object.values(byId).find((p) => hash(p.graph) === hash(n.graph))
        node.name = changed ? inverse?.name || 'undo_' + desc.name : desc.name
      }
      for (const part of children(n)) node[part] = annotate(n[part], desc[part])
      return node
    })
    return { ...template, ...g, nodes }
  }
  const graph = annotate(result, reference)
  inverseLabels.set(result, { original, graph })
  return graph
}

export function choices(items, selected) {
  let group
  let out = ''
  for (const item of items) {
    if (item.group !== group) {
      if (group) out += '</optgroup>'
      group = item.group
      out += '<optgroup label="' + esc(group) + '">'
    }
    out +=
      '<option value="' +
      esc(item.id) +
      '" ' +
      (item.id === selected ? 'selected' : '') +
      '>' +
      esc(item.name) +
      '</option>'
  }
  return out + (group ? '</optgroup>' : '')
}

export function browsePrograms(items, choose) {
  const dialog = $('catalog')
  const search = $('programSearch')
  search.value = ''
  const render = () => {
    const q = search.value.trim().toLowerCase()
    let group
    $('programChoices').innerHTML =
      items
        .map(({ name, graph, group: section }, i) => {
          const key = hash(graph)
          if (!name.toLowerCase().includes(q) && !key.includes(q)) return ''
          const heading = group !== section ? '<h2>' + esc(section) + '</h2>' : ''
          group = section
          return (
            heading +
            '<button data-choice="' +
            i +
            '"><b>' +
            esc(name) +
            '</b><span>' +
            arity(graph).join(' → ') +
            '</span><small>' +
            key.slice(0, 6) +
            '</small></button>'
          )
        })
        .join('') || '<p>No matches</p>'
  }
  search.oninput = render
  search.onkeydown = (e) => {
    if (e.key === 'Enter') $('programChoices').querySelector('button')?.click()
  }
  $('programChoices').onclick = (e) => {
    const b = e.target.closest('[data-choice]')
    if (!b) return
    dialog.close()
    choose(items[+b.dataset.choice])
  }
  render()
  dialog.showModal()
  search.focus()
}

export function programDialog(item, actions) {
  const { graph: g, name } = item
  const dialog = $('program')
  $('programTitle').textContent = name + ' · ' + arity(g).join(' → ') + ' · ' + hash(g).slice(0, 8)
  $('pinName').value = name
  $('programView').innerHTML = reflectionGraph(g)
  $('programText').textContent = printSurface(g)
  for (const [action, fn] of Object.entries(actions)) {
    const button = $(action + 'Program')
    button.hidden = !fn
    button.onclick = () => {
      dialog.close()
      fn({ ...item, name: $('pinName').value.trim() || name })
    }
  }
  dialog.showModal()
}

export function checkProgram(item) {
  const check = checkLinearity(item.graph)
  if (!check.ok) throw Error('Finish wiring ' + item.name + ' first · ' + check.errors[0])
  return item
}

export function argumentsDialog(item, tree, apply) {
  const dialog = $('arguments')
  const g = item.graph
  const xs = unpack(tree, arity(g)[0]) || defaults(item)
  const codecs = []
  $('argumentsTitle').textContent = 'Inputs · ' + item.name
  $('fields').innerHTML =
    xs
      .map((x, i) => {
        const shape = g.inShapes?.[i] || 'Tree'
        const label = g.inLabels?.[i] || 'in' + i
        let codec = shape === 'Nat' ? { decode: asNat, encode: nat } : word(shape === 'Bit' ? 'Bits1' : shape)
        let v
        try {
          v = codec?.decode(x)
        } catch {
          codec = null
        }
        codecs.push(codec)
        const type = codec ? shape : 'Tree'
        return (
          '<label>' +
          esc(label) +
          ' · ' +
          esc(type) +
          '<input spellcheck="false" value="' +
          (v ?? treeToBits(x)) +
          '">' +
          (codec ? '' : '<small>Preorder bits · Leaf = 0 · Fork of two leaves = 100</small>') +
          '</label>'
        )
      })
      .join('') || '<p>This program takes no inputs.</p>'
  const error = dialog.querySelector('[role="alert"]')
  error.textContent = ''
  dialog.querySelector('button').onclick = () => dialog.close()
  dialog.querySelector('form').onsubmit = (e) => {
    e.preventDefault()
    try {
      const values = [...$('fields').querySelectorAll('input')].map((field, i) => {
        const s = field.value.trim()
        if (!codecs[i]) return bitsToTree(s)
        if (!/^\d+$/.test(s)) throw Error('Expected a non-negative integer')
        if (g.inShapes[i] === 'Nat') {
          if (+s > 10000) throw Error('Nat is limited to 10000')
          return nat(+s)
        }
        return codecs[i].encode(s)
      })
      apply(pack(values))
      dialog.close()
    } catch (e) {
      error.textContent = e.message
    }
  }
  dialog.showModal()
  $('fields').querySelector('input')?.select()
}
