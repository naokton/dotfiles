import type { EngineInterface, Register } from 'claude-code'

// Saves the session's model, effort, context usage and rate limits in
// ~/.cache/claude-reader/SESSION-ID.json, for claude-reader.el.

let effort: string | undefined
let saved: string | undefined

const directory = async ($: EngineInterface) => `${await $.env.get('HOME')}/.cache/claude-reader`

async function save($: EngineInterface) {
  // Not in claude -p, which has no terminal for a reader to show.
  if (!(await $.session.surfaces()).includes('terminal')) return
  const { context, rateLimits } = await $.session.usage()
  const limit = (kind: string) => {
    const found = rateLimits.find(limit => limit.kind === kind)
    return found && {
      used: Math.round(found.percentUsed),
      resets_at: found.resetsAt && Math.round(Date.parse(found.resetsAt) / 1000),
    }
  }
  const status = JSON.stringify({
    model: await $.session.model(),
    effort,
    context: context.percent,
    five_hour: limit('five_hour'),
    seven_day: limit('seven_day'),
  })
  const file = `${await directory($)}/${await $.session.id()}.json`
  if (file + status === saved) return
  await $.fs.write(file, status)
  saved = file + status
}

export const register: Register = on => {
  // Unlike session.start, this fires after a /clear too.
  on('classic.SessionStart', async ($, e, next) => {
    await save($)
    await $.process.run(['find', await directory($), '-type', 'f', '-mtime', '+30', '-delete'])
    return next(e)
  })

  // No API has the current effort level, and only the logo is drawn again as
  // soon as it changes. The model's name there reads "Opus 5.6 with high effort".
  on('ui.render', { component: 'Welcome' }, async ($, e, next) => {
    if (e.props.isLive) {
      effort = e.props.model.match(/ with (\w+) effort$/)?.[1]
      await save($)
    }
    return next(e)
  })

  on('session.measure', async ($, e, next) => {
    await save($)
    return next(e)
  })

  // Within a turn, the context grows before session.measure fires.
  on('turn.step', async function* ($, e, next) {
    const result = yield* next(e)
    await save($)
    return result
  })
}
