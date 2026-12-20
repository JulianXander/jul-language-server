import { readdirSync, readFileSync, statSync } from 'fs';
import { dirname, extname, join } from 'path';
import {
	LanguageService,
	getLanguageService as getHtmlLanguageService,
} from 'vscode-html-languageservice';
import {
	CodeAction,
	CodeActionKind,
	CodeActionParams,
	CompletionItem,
	CompletionItemKind,
	Diagnostic,
	DiagnosticSeverity,
	DiagnosticTag,
	DocumentHighlight,
	InitializeParams,
	InitializeResult,
	Location,
	ProposedFeatures,
	Range,
	TextDocuments,
	TextDocumentSyncKind,
	TextEdit,
} from 'vscode-languageserver';
import { createConnection } from 'vscode-languageserver/node';
import {
	TextDocument
} from 'vscode-languageserver-textdocument';
import { URI } from 'vscode-uri';
import { isCoreLibPath } from 'jul-compiler/out/parser/parser.js';
// Prüft beim Laden die core-lib und setzt TypeScript, vor dem ersten loadFile.
import { coreLibPath } from 'jul-compiler/out/compiler/node-host.js';
import { readPlatforms, readWarnUnknown } from 'jul-compiler/out/compiler/config.js';
import { isFile } from 'jul-compiler/out/node-util.js';
import { loadFile, maxTypedFileSize, ProjectHost, recheckFile } from 'jul-compiler/out/compiler/project-loader.js';
import { CompilerErrorSeverity, ErrorCode, errorInfos } from 'jul-compiler/out/compiler-errors.js';
import { ImportedDependency, ParsedFile } from 'jul-compiler/out/syntax-tree.js';
import { ParsedDocuments } from 'jul-compiler/out/checker/checker.js';
import { getFileCheckResult } from 'jul-compiler/out/checker/check-result.js';
import { ReferenceIndex } from 'jul-compiler/out/checker/reference-index.js';
import { isDefined, isTestFilePath, isValidExtension, map } from 'jul-compiler/out/util.js';
import { createImportEdit, findImportCandidates } from './auto-import.js';
import { createChangeDebouncer } from './change-debouncer.js';
import { emptyLiteralsNotification, EmptyLiteralsParams, findEmptyLiterals } from './empty-literals.js';
import { getIgnoreCommentCodeActions } from './ignore-comment.js';
import {
	createRenameWorkspaceEdit,
	getDocumentHighlightLocations,
	getReferenceLocations,
	getRenameEdits,
	getRenameRange,
	getTargetsAt,
} from './references.js';
import { getDefinitionLocations } from './definition.js';
import { getDocumentSymbols } from './document-symbols.js';
import { getCompletionItems } from './completion.js';
import { getHover } from './hover.js';
import { getFoldingRanges } from './folding.js';
import { getDocumentFormattingEdits, getOnTypeFormattingEdits } from './formatting.js';
import { getSemanticTokens, semanticTokenLegend } from './semantic-tokens.js';
import { getSignatureHelp } from './signature-help.js';
import {
	recheckAllInDependencyOrder,
	recheckInDependencyOrder,
	recheckStaleDependencies,
} from './stale-files.js';
import { DiscoveredTest, findTests } from './test-discovery.js';
import { findExpressionInParsedFile, isImportPath } from './symbol-lookup.js';
import {
	pathToUri,
	positionedToRange,
} from './util.js';

// Über dieser Größe lädt der Server eine Datei nicht (Schutz vor Riesendateien), die Grenze ist die
// des Compilers, damit CLI und Server dieselben Typen sehen.
const maxFileSize = maxTypedFileSize;

// Create a connection for the server, using Node's IPC as a transport.
// Also include all preview / proposed LSP features.
const connection = createConnection(ProposedFeatures.all);

// Create a simple text document manager.
const documents: TextDocuments<TextDocument> = new TextDocuments(TextDocument);
const parsedDocuments: ParsedDocuments = {};
// Projektweiter Referenz-Index für Rename/Find-All-References, siehe
// jul-compiler/docs/cross-file-reference-index.md. Lebt so lange wie der Serverprozess, wird pro
// Datei bei jedem Recheck geleert und neu befüllt (siehe checkTypes-Aufrufe unten).
const referenceIndex = new ReferenceIndex();
// Reverse-Dependency-Map (wer importiert diese Datei, auch transitiv) für die Invalidierung - Typen
// fließen über Definitionen weiter (b = d), ParsedFile.dependencies kennt nur die Vorwärtsrichtung.
const dependents = new Map<string, Set<string>>();

function registerDependencies(filePath: string, dependencies: ImportedDependency[] | undefined): void {
	dependencies?.forEach(({ fullPath }) => {
		let dependentSet = dependents.get(fullPath);
		if (!dependentSet) {
			dependentSet = new Set();
			dependents.set(fullPath, dependentSet);
		}
		dependentSet.add(filePath);
	});
}

function unregisterDependencies(filePath: string, dependencies: ImportedDependency[] | undefined): void {
	dependencies?.forEach(({ fullPath }) => {
		dependents.get(fullPath)?.delete(filePath);
	});
}

/**
 * Alle Dateien, die filePath direkt oder transitiv importieren - müssen mit invalidiert
 * werden, wenn sich filePath ändert (Visited-Set schützt vor zyklischen Importen).
 */
function getTransitiveDependents(filePath: string): Set<string> {
	const result = new Set<string>();
	const queue = [filePath];
	while (queue.length) {
		const current = queue.shift()!;
		dependents.get(current)?.forEach(dependentPath => {
			if (!result.has(dependentPath)) {
				result.add(dependentPath);
				queue.push(dependentPath);
			}
		});
	}
	return result;
}

let hasDiagnosticRelatedInformationCapability = false;
/**
 * Der Client kann Änderungen eines Renames zur Bestätigung vorlegen (changeAnnotations mit
 * needsConfirmation, nur in documentChanges erlaubt).
 */
let hasChangeAnnotationCapability = false;
let htmlLanguageService: LanguageService;

/**
 * Wurzelordner des Workspace, aus params.workspaceFolders (bzw. dem älteren rootUri als Fallback).
 * Wird in onInitialized für den initialen Workspace-weiten Scan gebraucht - Rename/Find-All-
 * References über den ReferenceIndex kennen nur Dateien, die je geparst wurden, und ohne diesen
 * Scan wären das ausschließlich geöffnete Dateien plus deren Importe.
 */
let workspaceFolderPaths: string[] = [];

connection.onInitialize((params: InitializeParams) => {
	htmlLanguageService = getHtmlLanguageService();

	const capabilities = params.capabilities;

	hasDiagnosticRelatedInformationCapability = !!capabilities.textDocument?.publishDiagnostics?.relatedInformation;
	hasChangeAnnotationCapability = !!capabilities.workspace?.workspaceEdit?.changeAnnotationSupport
		&& !!capabilities.workspace.workspaceEdit.documentChanges;

	workspaceFolderPaths = params.workspaceFolders
		? params.workspaceFolders.map(folder => uriToPath(folder.uri))
		: params.rootUri
			? [uriToPath(params.rootUri)]
			: [];

	const result: InitializeResult = {
		capabilities: {
			codeActionProvider: {
				codeActionKinds: [CodeActionKind.QuickFix],
			},
			// Tell the client that this server supports code completion.
			completionProvider: {
				resolveProvider: true,
				triggerCharacters: ['.', '/'],
			},
			definitionProvider: true,
			documentHighlightProvider: true,
			documentFormattingProvider: true,
			documentOnTypeFormattingProvider: {
				firstTriggerCharacter: '\n',
			},
			foldingRangeProvider: true,
			documentSymbolProvider: true,
			hoverProvider: true,
			referencesProvider: true,
			renameProvider: {
				prepareProvider: true,
			},
			semanticTokensProvider: {
				legend: semanticTokenLegend,
				full: true,
			},
			signatureHelpProvider: {
				triggerCharacters: ['(', ' ', '\n'],
			},
			textDocumentSync: TextDocumentSyncKind.Incremental,
		},
	};
	return result;
});

/**
 * Alle Dateien mit importierbarer Extension unterhalb folder, rekursiv - node_modules/out
 * ausgenommen, analog zu findJulFiles in den Test-/Bench-Skripten.
 */
function findIndexableFiles(folder: string): string[] {
	let entries;
	try {
		entries = readdirSync(folder, { withFileTypes: true });
	} catch {
		return [];
	}
	return entries.flatMap(entry => {
		if (entry.isDirectory()) {
			return entry.name === 'node_modules' || entry.name === 'out'
				? []
				: findIndexableFiles(join(folder, entry.name));
		}
		return isValidExtension(extname(entry.name))
			? [join(folder, entry.name)]
			: [];
	});
}

/**
 * Parst+checkt den gesamten Workspace einmal beim Start. Ohne das kennt der ReferenceIndex nur
 * geöffnete Dateien plus deren Importe - Rename/Find-All-References würden Importeure übersehen,
 * die nie geöffnet wurden und auch nicht transitiv von einer geöffneten Datei importiert werden.
 */
connection.onInitialized(() => {
	workspaceFolderPaths.forEach(folderPath => {
		findIndexableFiles(folderPath).forEach(filePath => {
			parseDocumentByPath(filePath);
		});
	});
});

//#region diagnostics

/**
 * uri wird bewusst vom Aufrufer übergeben statt aus dem Dateipfad neu gebaut: URI.file(path)
 * normalisiert unter Windows die Laufwerksbuchstaben-Schreibweise anders als die vom Client
 * gesendete URI (z.B. "C:" -> "c:") - ein Roundtrip über den Pfad würde die URI-Strings
 * auseinanderlaufen lassen, unter denen der Client seine offenen Dokumente führt.
 */
function sendDiagnosticsForFile(uri: string, parsed: ParsedFile, version?: number): void {
	const { errors } = parsed.checked!;
	const diagnostics: Diagnostic[] = errors.map(error => {
		const diagnostic: Diagnostic = {
			severity: diagnosticSeverities[errorInfos[error.code].severity],
			range: positionedToRange(error),
			code: error.code,
			message: error.message,
			source: 'jul'
		};
		// Der Editor graut den Namen aus, statt ihn zu unterstreichen.
		if (error.code === ErrorCode.unusedDefinition) {
			diagnostic.tags = [DiagnosticTag.Unnecessary];
		}
		if (error.expectedIndent !== undefined) {
			diagnostic.data = { expectedIndent: error.expectedIndent };
		}
		if (hasDiagnosticRelatedInformationCapability && error.relatedInformation) {
			diagnostic.relatedInformation = [
				{
					location: {
						uri,
						range: positionedToRange(error.relatedInformation),
					},
					message: error.relatedInformation.message,
				},
			];
		}
		return diagnostic;
	});
	connection.sendDiagnostics({ uri, diagnostics, version });
}

/**
 * Dateien, die eine geänderte Datei importieren und noch mit dem alten Stand der Import-Typen
 * geprüft sind. Ihr Recheck kostet ein Vielfaches des Parsens der getippten Datei und würde beim
 * Tippen jede Anfrage blockieren, deshalb läuft er erst nach einer Pause oder wenn eine Anfrage
 * die Datei braucht. Die Reihenfolge der Vormerkung ist beliebig, geprüft wird in
 * Abhängigkeitsreihenfolge (siehe stale-files.ts).
 */
const staleDependents = new Set<string>();
const staleDependentsDelayMs = 300;
let staleDependentsTimer: NodeJS.Timeout | undefined;

/**
 * Merkt die (transitiven) Dateien vor, die filePath importieren. Ihre inferierten Importtypen bzw.
 * der Referenz-Index können sich geändert haben, sie brauchen einen Recheck samt Diagnostics.
 */
function markDependentsStale(filePath: string): void {
	getTransitiveDependents(filePath).forEach(dependentPath => {
		staleDependents.add(dependentPath);
	});
	restartStaleDependentsTimer();
}

/** Jeder Tastendruck verschiebt den Recheck, damit er nie mitten im Tippen läuft. */
function restartStaleDependentsTimer(): void {
	if (!staleDependents.size) {
		return;
	}
	clearTimeout(staleDependentsTimer);
	staleDependentsTimer = setTimeout(() => recheckStaleDependents(), staleDependentsDelayMs);
}

/**
 * Rechecked die vorgemerkten Importeure und sendet ihre Diagnostics. Mit path nur diese Datei samt
 * den vorgemerkten Dateien, die sie importiert.
 */
function recheckStaleDependents(path?: string): void {
	if (path === undefined) {
		recheckAllInDependencyOrder(staleDependents, getDependencyPaths, recheckDocument);
	}
	else {
		recheckInDependencyOrder(staleDependents, path, getDependencyPaths, recheckDocument);
	}
	if (!staleDependents.size) {
		clearTimeout(staleDependentsTimer);
	}
}

function getDependencyPaths(path: string): string[] {
	return parsedDocuments[path]?.dependencies?.map(dependency => dependency.fullPath) ?? [];
}

/**
 * Prüft eine geladene Datei erneut und sendet ihre Diagnostics. Ohne neues Parsen: Die Datei selbst
 * hat sich nicht geändert (das meldet ihr eigenes Änderungsereignis), nur eine, die sie importiert.
 */
function recheckDocument(path: string): void {
	const parsed = parsedDocuments[path];
	if (!parsed) {
		return;
	}
	recheckFile(parsed, parsedDocuments, projectHost);
	sendDiagnosticsForFile(pathToUri(path), parsed);
}

// This event is emitted when the text document first opened or when its content has changed.
// parse document, fill parsedDocuments and sendDiagnostics
function processDocumentChange(textDocument: TextDocument): void {
	const text = textDocument.getText();
	if (text.length > maxFileSize) {
		return;
	}
	const path = uriToPath(textDocument.uri);
	// Sonst wird die Datei gegen Importe geprüft, die selbst noch auf ihren Recheck warten. Die
	// Abhängigkeiten des bisherigen Stands, neue Importe lädt loadFile ohnehin frisch.
	recheckStaleDependencies(staleDependents, path, getDependencyPaths, recheckDocument);
	const parsed = parseDocumentByCode(text, path);
	// Ist mit dem neuen Inhalt geprüft.
	staleDependents.delete(path);
	sendDiagnosticsForFile(textDocument.uri, parsed, textDocument.version);
	const emptyLiterals: EmptyLiteralsParams = {
		uri: textDocument.uri,
		version: textDocument.version,
		ranges: findEmptyLiterals(parsed),
	};
	connection.sendNotification(emptyLiteralsNotification, emptyLiterals);
	// Andere Dateien importieren evtl. diese - ihre Typen/Referenzen müssen neu berechnet werden.
	markDependentsStale(path);
}

/**
 * Änderungen derselben Datei werden zusammengefasst, siehe change-debouncer.ts. Anfragen, die den
 * Syntaxbaum lesen, rufen vorher flushPendingChanges auf und sehen so nie einen veralteten Stand.
 */
const changeDebouncer = createChangeDebouncer<TextDocument>(
	(_uri, textDocument) => processDocumentChange(textDocument),
	100,
	500,
);

function flushPendingChanges(): void {
	changeDebouncer.flushAll();
	recheckStaleDependents();
}

documents.onDidChangeContent(change => {
	restartStaleDependentsTimer();
	changeDebouncer.schedule(change.document.uri, change.document);
});

documents.onDidClose(close => {
	changeDebouncer.forget(close.document.uri);
});

/**
 * Derselbe Ladeweg wie in der CLI (project-loader.ts). Obendrauf pflegt der Server nur seinen
 * Abhängigkeitsgraphen in umgekehrter Richtung.
 */
const projectHost: ProjectHost = {
	readSource: path => {
		const code = tryReadTextFile(path);
		if (code === undefined) {
			return { type: 'notFound' };
		}
		if (code.length > maxFileSize) {
			return { type: 'skipped' };
		}
		return { type: 'code', code: code };
	},
	fileExists: isFile,
	// Wie warnUnknown aus der jul-config.yaml der Datei.
	platforms: readPlatforms,
	// Die jul-config.yaml der Datei entscheidet, der Server hält mehrere Projekte.
	warnUnknown: readWarnUnknown,
	// Hinweise zeigt nur der Editor, deshalb rechnet nur der Server sie aus.
	reportBranchingFallback: true,
	referenceIndex: referenceIndex,
	onParsed: (parsed, previous) => {
		unregisterDependencies(parsed.filePath, previous?.dependencies);
		registerDependencies(parsed.filePath, parsed.dependencies);
		if (isTestFilePath(parsed.filePath)) {
			notifyTestsChanged(parsed.filePath, findTests(parsed));
		}
	},
};

/**
 * Parst text (Editor-Inhalt) neu, lädt fehlende Importe von der Platte und checkt.
 */
function parseDocumentByCode(text: string, path: string): ParsedFile {
	return loadFile(path, parsedDocuments, projectHost, text);
}

/**
 * Lädt path von der Platte, sofern noch nicht geladen, und checkt.
 */
function parseDocumentByPath(path: string): void {
	loadFile(path, parsedDocuments, projectHost);
}
//#endregion diagnostics

connection.onDidChangeWatchedFiles(changeParams => {
	flushPendingChanges();
	// Für eine im Editor geöffnete Datei gilt der Editor-Inhalt, auch ungespeichert. Lädt der Editor
	// den neuen Plattenstand, meldet er das selbst per didChange. Sonst würde der Plattenstand den
	// Editor-Inhalt in parsedDocuments ersetzen und beim nächsten Recheck dessen Fehler melden.
	const changedFilePaths = changeParams.changes
		.filter(fileChange => !documents.get(fileChange.uri))
		.map(fileChange => uriToPath(fileChange.uri))
		.filter(path => {
			return !!parsedDocuments[path];
		});
	// Eine neue Testdatei importiert niemand, ohne das Laden hier fehlte sie im Test Explorer, bis
	// sie jemand öffnet.
	changeParams.changes
		.map(fileChange => uriToPath(fileChange.uri))
		.filter(path => isTestFilePath(path) && !parsedDocuments[path])
		.forEach(parseDocumentByPath);

	// Transitiv betroffene Dateien (über dependents) VOR dem
	// Neu-Parsen ermitteln - danach kennen wir die alten Import-Kanten nicht mehr.
	const transitivelyAffected = new Set<string>();
	changedFilePaths.forEach(path => {
		getTransitiveDependents(path).forEach(dependentPath => transitivelyAffected.add(dependentPath));
	});
	changedFilePaths.forEach(path => transitivelyAffected.delete(path));

	// clean invalidated data
	changedFilePaths.forEach((path) => {
		unregisterDependencies(path, parsedDocuments[path]?.dependencies);
		delete parsedDocuments[path];
	});
	// recalculate data
	changedFilePaths.forEach((path) => {
		parseDocumentByPath(path);
		const parsed = parsedDocuments[path];
		// Sonst blieben die Diagnostics des alten Inhalts stehen, bis die Datei als Importeur einer
		// anderen neu geprüft wird.
		if (parsed?.checked) {
			sendDiagnosticsForFile(pathToUri(path), parsed);
			return;
		}
		// Gelöscht (oder zu groß): loadFile liefert keinen Stand, onParsed kommt nicht.
		connection.sendDiagnostics({ uri: pathToUri(path), diagnostics: [] });
		if (isTestFilePath(path)) {
			notifyTestsChanged(path, []);
		}
	});
	// In Abhängigkeitsreihenfolge, sonst sieht ein Importeur neue und alte Typen gemischt.
	changedFilePaths.forEach(path => staleDependents.delete(path));
	transitivelyAffected.forEach(path => staleDependents.add(path));
	recheckStaleDependents();
});

//#region autocomplete
// This handler provides the initial list of the completion items.
connection.onCompletion(completionParams => {
	flushPendingChanges();
	const documentUri = completionParams.textDocument.uri;
	const documentPath = uriToPath(documentUri);
	const parsedFile = parsedDocuments[documentPath];
	if (!parsedFile) {
		return;
	}
	const folderPath = dirname(documentPath);
	const position = completionParams.position;
	const rowIndex = position.line;
	const columnIndex = position.character;
	// TODO sortierung type/nicht-type, bei normaler stelle erst nicht-types, bei type erst types/nur types?
	// todo / (nested field)
	// const foundSymbol = getSymbolDefinition(parsed, rowIndex, columnIndex);
	// if (!foundSymbol) {
	// 	return;
	// }

	// Get symbols from containing scopes
	const { expression, scopes } = findExpressionInParsedFile(parsedFile, rowIndex, columnIndex);

	//#region embbeded language
	const embeddedLanguage = expression?.type === 'text' && expression.language;
	switch (embeddedLanguage) {
		case 'html':
			const textDocument = documents.get(documentUri);
			if (!textDocument) {
				break;
			}
			// TODO
			// Get virtual html document, with all non-html code replaced with whitespace
			// const embedded = documentRegions.get(document).getEmbeddedDocument('html');
			const embedded = textDocument;
			// Compute a response with vscode-html-languageservice
			const parsedHtml = htmlLanguageService.parseHTMLDocument(textDocument);
			return htmlLanguageService.doComplete(embedded, position, parsedHtml);
		case 'js':
			// TODO
			break;
		default:
			break;
	}
	//#endregion embbeded language

	if (expression?.type === 'text') {
		//#region import path
		if (isImportPath(expression)) {
			const rawImportedPath = expression.values[0]?.type === 'textToken'
				? expression.values[0].value
				: undefined;
			let entryFolderPath = folderPath;
			let entries;
			if (rawImportedPath) {
				const importedFullPath = join(folderPath, rawImportedPath);
				// ein vollständig getippter Dateipfad ist der Normalfall, kein Fehler
				if (statSync(importedFullPath, { throwIfNoEntry: false })?.isDirectory()) {
					entryFolderPath = importedFullPath;
					entries = readdirSync(entryFolderPath, { withFileTypes: true });
				}
			}
			if (!entries) {
				entryFolderPath = folderPath;
				entries = readdirSync(entryFolderPath, { withFileTypes: true });
			}
			return entries.map(entry => {
				const entryName = entry.name;
				const isDirectory = entry.isDirectory();
				// selbst import nicht vorschlagen
				if (!isDirectory) {
					const entryFilePath = join(entryFolderPath, entryName);
					if (entryFilePath === documentPath) {
						return undefined;
					}
				}
				// nur Dateien mit importierbarer extension vorschlagen
				// TODO nur Ordner, die importierbare Dateien enthalten vorschlagen
				const extension = extname(entryName);
				if (!isDirectory) {
					if (!isValidExtension(extension)) {
						return undefined;
					}
				}
				const completionItem: CompletionItem = {
					label: entryName,
					insertText: (rawImportedPath
						? ''
						: './') + entryName,
					kind: isDirectory
						? CompletionItemKind.Folder
						: CompletionItemKind.File,
					detail: undefined,
					documentation: undefined,
				};
				return completionItem;
			}).filter(isDefined);
		}
		//#endregion import path
	}

	return getCompletionItems(getFileCheckResult(parsedFile), expression, scopes, rowIndex, columnIndex, isCoreLibPath(documentPath));
});


// This handler resolves additional information for the item selected in
// the completion list.
connection.onCompletionResolve((item: CompletionItem): CompletionItem => {
	if (item.data === 1) {
		item.detail = 'TypeScript details';
		item.documentation = 'TypeScript documentation';
	} else if (item.data === 2) {
		item.detail = 'JavaScript details';
		item.documentation = 'JavaScript documentation';
	}
	return item;
});
//#endregion autocomplete

//#region function signature help
connection.onSignatureHelp(signatureParams => {
	const parsed = getParsedFileByUri(signatureParams.textDocument.uri);
	if (!parsed) {
		return;
	}
	return getSignatureHelp(parsed, signatureParams.position.line, signatureParams.position.character);
});
//#endregion function signature help

connection.languages.semanticTokens.on(params =>
	// Dateien über maxFileSize stehen gar nicht erst in parsedDocuments.
	getSemanticTokens(getParsedFileByUri(params.textDocument.uri)));


connection.onFoldingRanges(params => {
	flushPendingChanges();
	const rows = documents.get(params.textDocument.uri)?.getText().split('\n') ?? [];
	return getFoldingRanges(getParsedFileByUri(params.textDocument.uri), rows);
});

//#region formatting
connection.onDocumentFormatting(params => {
	const code = documents.get(params.textDocument.uri)?.getText();
	if (code === undefined || !isJulUri(params.textDocument.uri)) {
		return [];
	}
	return getDocumentFormattingEdits(code, uriToPath(params.textDocument.uri));
});

connection.onDocumentOnTypeFormatting(params => {
	const code = documents.get(params.textDocument.uri)?.getText();
	if (code === undefined || !isJulUri(params.textDocument.uri)) {
		return [];
	}
	return getOnTypeFormattingEdits(code, uriToPath(params.textDocument.uri), params.position);
});

/**
 * Der Formatter kennt nur die Syntax von .jul, eingebundene .json/.yaml/.ts bleiben unberührt.
 */
function isJulUri(uri: string): boolean {
	return extname(uriToPath(uri)) === '.jul';
}
//#endregion formatting

//#region tests
/**
 * Zuletzt an den Client gemeldete Tests je Testdatei, als JSON. Beim Tippen wird jede Änderung neu
 * geparst, gemeldet wird nur, was sich an den Tests geändert hat.
 */
const sentTests = new Map<string, string>();

function notifyTestsChanged(filePath: string, tests: DiscoveredTest[]): void {
	const testsJson = JSON.stringify(tests);
	if (sentTests.get(filePath) === testsJson) {
		return;
	}
	sentTests.set(filePath, testsJson);
	connection.sendNotification('jul/testsChanged', { uri: pathToUri(filePath), tests: tests });
}

/**
 * Alle Tests des Workspace für den Test Explorer (siehe test-explorer.ts der Extension). Danach
 * kommen Änderungen über jul/testsChanged.
 */
connection.onRequest('jul/tests', () =>
	Object.values(parsedDocuments)
		.filter(parsed => isTestFilePath(parsed.filePath))
		.map(parsed => {
			const tests = findTests(parsed);
			sentTests.set(parsed.filePath, JSON.stringify(tests));
			return { uri: pathToUri(parsed.filePath), tests: tests };
		}));
//#endregion tests

//#region go to definition
// Go to definition auf builtIns führt in die core-lib. Statt die kompilierte Kopie in out/
// als editierbare Datei zu öffnen, liefert der Server ihren Inhalt an ein read only
// virtual document des Clients. Siehe extension.ts, coreLibScheme.
const coreLibUri = 'jul-core-lib:/core-lib.jul';
connection.onRequest('jul/coreLibContent', () =>
	tryReadTextFile(coreLibPath) ?? '');
connection.onDefinition((definitionParams) => {
	flushPendingChanges();
	const parsedFile = parsedDocuments[uriToPath(definitionParams.textDocument.uri)];
	if (!parsedFile) {
		return;
	}
	const locations = getDefinitionLocations(parsedFile, definitionParams.position.line, definitionParams.position.character, parsedDocuments, referenceIndex);
	if (!locations.length) {
		return;
	}
	return locations.map((location): Location => ({
		uri: location.filePath === undefined
			? coreLibUri
			: pathToUri(location.filePath),
		range: positionedToRange(location),
	}));
});
//#endregion go to definition

//#region hover
connection.onHover((hoverParams) => {
	const documentUri = hoverParams.textDocument.uri;
	const parsed = getParsedFileByUri(documentUri);
	if (!parsed) {
		return;
	}
	const folderPath = dirname(uriToPath(documentUri));
	const contents = getHover(parsed, hoverParams.position.line, hoverParams.position.character, folderPath, parsedDocuments);
	return contents && { contents: contents };
});
//#endregion hover

//#region rename
connection.onPrepareRename(prepareRenameParams => {
	const parsedFile = getParsedFileByUri(prepareRenameParams.textDocument.uri);
	if (!parsedFile) {
		return;
	}
	const range = getRenameRange(parsedFile, prepareRenameParams.position.line, prepareRenameParams.position.character, parsedDocuments);
	return range && positionedToRange(range);
});

connection.onRenameRequest(renameParams => {
	const parsedFile = getParsedFileByUri(renameParams.textDocument.uri);
	if (!parsedFile) {
		return;
	}
	const targets = getTargetsAt(parsedFile, renameParams.position.line, renameParams.position.character, parsedDocuments, referenceIndex);
	if (!targets) {
		return;
	}
	return createRenameWorkspaceEdit(
		getRenameEdits(targets, renameParams.newName, referenceIndex, parsedDocuments),
		hasChangeAnnotationCapability);
});
//#endregion rename

//#region codeAction
function spaceIndentationTextEdit(range: Range, expectedIndent: number): TextEdit {
	return {
		range,
		newText: '\t'.repeat(expectedIndent),
	};
}

function getSpaceIndentationCodeActions(
	documentUri: string,
	parsedFile: ParsedFile,
	params: CodeActionParams,
): CodeAction[] {
	const hasSpaceIndentationHere = params.context.diagnostics
		.some(diagnostic => diagnostic.code === ErrorCode.spaceIndentation);
	if (!hasSpaceIndentationHere) {
		return [];
	}
	// Eine Zeile einzeln zu fixen bringt wenig - Space-Einrückung tritt praktisch immer gebündelt
	// auf (ein ganzer eingefügter Block oder eine ganze Datei). Deshalb nur ein Fix für alle
	// Stellen der Datei, aus dem zuletzt geprüften Stand geholt statt aus params.context.diagnostics
	// (das ist auf die angefragte Range beschränkt).
	const spaceIndentationErrors = parsedFile.checked?.errors
		.filter((error): error is typeof error & { expectedIndent: number; } =>
			error.code === ErrorCode.spaceIndentation && error.expectedIndent !== undefined)
		?? [];
	if (!spaceIndentationErrors.length) {
		return [];
	}
	return [{
		title: `Convert indentation to tabs (${spaceIndentationErrors.length} Stellen in dieser Datei)`,
		kind: CodeActionKind.QuickFix,
		isPreferred: true,
		edit: {
			changes: {
				[documentUri]: spaceIndentationErrors.map(error =>
					spaceIndentationTextEdit(positionedToRange(error), error.expectedIndent)),
			},
		},
	}];
}

/**
 * Bietet für jedes unbekannte Symbol die Dateien des Projekts an, die es definieren.
 * Anders als beim Einrückungsfix ist die Beschränkung auf params.context.diagnostics hier richtig:
 * es geht um genau die Stelle, an der der Nutzer steht.
 */
function getAutoImportCodeActions(
	documentUri: string,
	parsedFile: ParsedFile,
	params: CodeActionParams,
): CodeAction[] {
	const documentPath = uriToPath(documentUri);
	return params.context.diagnostics.flatMap(diagnostic => {
		if (diagnostic.code !== ErrorCode.notDefined) {
			return [];
		}
		const start = diagnostic.range.start;
		// Name aus dem Baum holen, nicht aus der Fehlermeldung parsen
		const { expression } = findExpressionInParsedFile(parsedFile, start.line, start.character);
		if (expression?.type !== 'reference') {
			return [];
		}
		const name = expression.name.name;
		const candidates = findImportCandidates(name, documentPath, parsedDocuments);
		return candidates.map(candidate => {
			const textEdit = createImportEdit(parsedFile, candidate, name, start.line);
			if (!textEdit) {
				return undefined;
			}
			const codeAction: CodeAction = {
				title: `Import '${name}' from '${candidate.importPath}'`,
				kind: CodeActionKind.QuickFix,
				isPreferred: candidates.length === 1,
				diagnostics: [diagnostic],
				edit: {
					changes: {
						[documentUri]: [textEdit],
					},
				},
			};
			return codeAction;
		}).filter(isDefined);
	});
}

connection.onCodeAction((params: CodeActionParams): CodeAction[] => {
	const documentUri = params.textDocument.uri;
	const parsedFile = getParsedFileByUri(documentUri);
	if (!parsedFile) {
		return [];
	}
	const lines = documents.get(documentUri)?.getText().split('\n') ?? [];
	return [
		...getSpaceIndentationCodeActions(documentUri, parsedFile, params),
		...getAutoImportCodeActions(documentUri, parsedFile, params),
		...getIgnoreCommentCodeActions(documentUri, lines, params.context.diagnostics),
	];
});
//#endregion codeAction

//#region references
connection.onReferences(referenceParams => {
	const parsedFile = getParsedFileByUri(referenceParams.textDocument.uri);
	if (!parsedFile) {
		return;
	}
	const targets = getTargetsAt(parsedFile, referenceParams.position.line, referenceParams.position.character, parsedDocuments, referenceIndex);
	if (!targets) {
		return;
	}
	return getReferenceLocations(targets, referenceIndex, referenceParams.context.includeDeclaration)
		.map((location): Location => ({
			uri: pathToUri(location.filePath),
			range: positionedToRange(location),
		}));
});
//#endregion references

//#region document highlight
connection.onDocumentHighlight(highlightParams => {
	const parsedFile = getParsedFileByUri(highlightParams.textDocument.uri);
	if (!parsedFile) {
		return;
	}
	return getDocumentHighlightLocations(parsedFile, highlightParams.position.line, highlightParams.position.character, parsedDocuments, referenceIndex)
		.map((location): DocumentHighlight => ({ range: positionedToRange(location) }));
});
//#endregion document highlight

//#region document symbols
connection.onDocumentSymbol(documentSymbolParams => {
	flushPendingChanges();
	const parsedFile = parsedDocuments[uriToPath(documentSymbolParams.textDocument.uri)];
	return parsedFile && getDocumentSymbols(parsedFile);
});
//#endregion document symbols

// Make the text document manager listen on the connection
// for open, change and close text document events
documents.listen(connection);

// Listen on the connection
connection.listen();

//#region helper

// Rename/Find-All-References laufen über den ReferenceIndex (siehe oben, Region "rename"/
// "references") statt über eine Textsuche pro Datei - der Index kennt die tatsächlich aufgelösten
// Bindungen (inkl. Scope/Shadowing/Cross-File), eine Textsuche wäre hier nur eine Annäherung.

/**
 * Der Compiler kennt die LSP-Zahlen nicht - er läuft auch als CLI.
 * Hier werden seine Werte auf DiagnosticSeverity übersetzt.
 */
const diagnosticSeverities: { [Severity in CompilerErrorSeverity]: DiagnosticSeverity; } = {
	error: DiagnosticSeverity.Error,
	warning: DiagnosticSeverity.Warning,
	hint: DiagnosticSeverity.Hint,
};

//#region uri

function uriToPath(uri: string): string {
	return URI.parse(uri).fsPath;
}

function getParsedFileByUri(uri: string): ParsedFile | undefined {
	changeDebouncer.flushAll();
	const path = uriToPath(uri);
	recheckStaleDependents(path);
	const parsed = parsedDocuments[path];
	return parsed;
}

//#endregion uri

function tryReadTextFile(path: string): string | undefined {
	try {
		return readFileSync(path).toString();
	}
	catch (error) {
		console.error(error);
		return undefined;
	}
}

//#endregion helper
