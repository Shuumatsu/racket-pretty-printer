import { spawnSync } from 'child_process'

export type FormatResult<T> =
    | { ok: true; value: T }
    | { ok: false; message: string }

export function formatRacket(source: string, width?: number, ribbon?: number): FormatResult<string> {
    const args = ['--stdin']
    if (width !== undefined) args.push('--width', String(width))
    if (ribbon !== undefined) args.push('--ribbon', String(ribbon))

    const { error, signal, status, stderr, stdout } = spawnSync('racket-pretty-printer', args, {
        input: source,
        encoding: 'utf8',
    })

    if (error) return { ok: false, message: error.message }
    if (signal) return { ok: false, message: `Formatter stopped by ${signal}.` }
    if (stderr) return { ok: false, message: stderr.trim() || 'Formatter wrote to stderr.' }
    if (status !== 0) return { ok: false, message: `Formatter exited with status ${status}.` }

    return { ok: true, value: stdout }
}
