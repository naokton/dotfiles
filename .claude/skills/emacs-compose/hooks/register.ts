import type { Register } from 'claude-code'

// /compose writes the prompt draft to claude-draft-<session id>.md in the
// plugin's data folder, opens it with emacsclient without suspending the TUI,
// and puts the saved text back in the prompt box when the buffer is finished
// (C-x #). The file exists exactly while a draft is out, so a second /compose
// reopens it rather than overwriting it: a draft the box does not take, as
// under a dialog, stays out. Emacs hears of each fill, to press Enter for a
// draft it was asked to send.
export const register: Register = on => {
  // The draft files an emacsclient waits for, one each.
  const waiting = new Set<string>()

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

    let written: string | undefined
    if (!(await $.fs.exists(file))) {
      written = (await $.prompt.read()).text
      await $.fs.write(file, written)
    }
    // Without an edit, the file would hide a later prompt from /compose.
    const discardUnedited = async () => {
      if ((await $.fs.exists(file)) && (await $.fs.read(file)) === written) {
        await $.process.run(['rm', file])
      }
    }

    if (waiting.has(file)) {
      // Only show the draft again: the emacsclient that waits takes it.
      await $.process.run(['emacsclient', '-n', file])
      return {}
    }
    waiting.add(file)

    void (async () => {
      try {
        const child = $.process.spawn({ argv: ['emacsclient', file] })
        let stderr = ''
        for await (const { stream, text } of child) {
          if (stream === 'stderr') stderr += text
        }
        const { code, signal } = await child.result
        if (code !== 0) throw new Error(`emacsclient failed: ${stderr.trim() || signal}`)
        const edited = (await $.fs.read(file)).replace(/\n+$/, '')
        const { isFilled, refusal } = await $.prompt.fill({ text: edited, mode: 'replace' })
        if (isFilled) {
          await $.process.run(['rm', file])
        } else {
          $.ui.toast(`compose: the prompt box refused the draft (${refusal ?? 'unknown'}); /compose reopens it`)
        }
        // JSON strings read as Elisp strings.
        const report = `(when (fboundp 'my/claude-draft-filled) (my/claude-draft-filled ${JSON.stringify(file)} ${isFilled ? 't' : 'nil'} ${JSON.stringify(refusal ?? '')}))`
        await $.process.run(['emacsclient', '--eval', report])
      } catch (err) {
        $.ui.toast(`compose: ${String(err)}`)
        await discardUnedited()
      } finally {
        waiting.delete(file)
      }
    })()

    return {}
  })
}
