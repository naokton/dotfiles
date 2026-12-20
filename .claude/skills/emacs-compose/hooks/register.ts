import type { Register } from 'claude-code'

// /compose writes the prompt draft to claude-draft-<session id>.md in the
// plugin's data folder, opens it with emacsclient without suspending the TUI,
// and puts the saved text back in the prompt box when the buffer is finished
// (C-x #). The file exists exactly while a draft is out, so a second /compose
// reopens it rather than overwriting it.
export const register: Register = on => {
  on('session.start', async ($, e, next) => {
    await $.command.register({
      name: 'compose',
      description: 'Edit the prompt draft in Emacs (emacsclient)',
      immediate: true,
      isTerminalOnly: true,
    })
    return next(e)
  })

  on('command.run', { command: 'compose' }, async $ => {
    const { CLAUDE_PLUGIN_DATA: data } = await $.process.hookEnv()
    const file = `${data}/claude-draft-${await $.session.id()}.md`

    const argv = ['emacsclient', file]
    if (!(await $.fs.exists(file))) {
      const { text, cursor } = await $.prompt.read()
      await $.fs.write(file, text)
      // emacsclient's +LINE:COLUMN is 1-based on both.
      const before = text.slice(0, cursor).split('\n')
      argv.splice(1, 0, `+${before.length}:${(before.at(-1) ?? '').length + 1}`)
    }

    void (async () => {
      try {
        const child = $.process.spawn({ argv })
        let stderr = ''
        for await (const { stream, text } of child) {
          if (stream === 'stderr') stderr += text
        }
        const { code, signal } = await child.result
        if (code !== 0) {
          $.ui.toast(`emacsclient failed: ${stderr.trim() || signal}`)
          return
        }
        // C-x # finishes every emacsclient waiting on the buffer; the first
        // to get here takes the draft and removes the file.
        if (!(await $.fs.exists(file))) return
        const edited = (await $.fs.read(file)).replace(/\n+$/, '')
        await $.process.run(['rm', file])
        await $.prompt.fill({ text: edited, mode: 'replace' })
      } catch (err) {
        $.ui.toast(`compose: ${String(err)}`)
      }
    })()

    return {}
  })
}
