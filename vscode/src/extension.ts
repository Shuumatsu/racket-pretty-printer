import * as vscode from 'vscode'
import { formatRacket, FormatResult } from './formatter'

function buildFormattingEdit(document: vscode.TextDocument): FormatResult<vscode.TextEdit> {
    const source = document.getText()
    const config = vscode.workspace.getConfiguration('racket-pretty-printer')
    const result = formatRacket(source, config.get<number>('width'), config.get<number>('ribbon'))
    if (!result.ok) return result

    const range = new vscode.Range(document.positionAt(0), document.positionAt(source.length))
    return { ok: true, value: vscode.TextEdit.replace(range, result.value) }
}

export function activate(context: vscode.ExtensionContext) {
    context.subscriptions.push(
        vscode.commands.registerCommand('extension.racket-pretty', () => {
            const { activeTextEditor } = vscode.window

            if (!activeTextEditor) return

            const { document } = activeTextEditor
            const result = buildFormattingEdit(document)
            if (!result.ok) {
                vscode.window.showErrorMessage(`Racket formatting failed: ${result.message}`)
                return
            }

            const edit = new vscode.WorkspaceEdit()
            edit.set(document.uri, [result.value])
            return vscode.workspace.applyEdit(edit)
        }),
        vscode.languages.registerDocumentFormattingEditProvider(
            { pattern: '**/*.rkt' },
            {
                provideDocumentFormattingEdits(document) {
                    const result = buildFormattingEdit(document)
                    return result.ok ? [result.value] : Promise.reject(new Error(result.message))
                },
            }
        )
    )
}
