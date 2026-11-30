import { expect } from 'chai';
import { join } from 'path';
import { ParsedDocuments } from 'jul-compiler/out/checker/checker.js';
import { createInMemoryHost, loadFile, recheckFile } from 'jul-compiler/out/compiler/project-loader.js';
import {
	recheckAllInDependencyOrder,
	recheckInDependencyOrder,
	recheckStaleDependencies,
} from './stale-files.js';

function setup(graph: { [path: string]: string[]; }) {
	const rechecked: string[] = [];
	return {
		getDependencies: (path: string) => graph[path] ?? [],
		recheck: (path: string) => {
			rechecked.push(path);
		},
		rechecked: rechecked,
	};
}

describe('stale-files', () => {
	it('prüft eine vorgemerkte Datei nach den vorgemerkten Dateien, die sie importiert', () => {
		// log importiert types und logic, logic importiert types, log ist vor logic vorgemerkt
		const { getDependencies, recheck, rechecked } = setup({
			log: ['types', 'logic'],
			logic: ['types'],
		});
		const stale = new Set(['log', 'logic']);
		recheckAllInDependencyOrder(stale, getDependencies, recheck);
		expect(rechecked).to.deep.equal(['logic', 'log']);
		expect(stale.size).to.equal(0);
	});

	it('prüft nicht vorgemerkte Dateien nicht', () => {
		const { getDependencies, recheck, rechecked } = setup({
			log: ['types', 'logic'],
			logic: ['types'],
		});
		recheckInDependencyOrder(new Set(['log']), 'log', getDependencies, recheck);
		expect(rechecked).to.deep.equal(['log']);
	});

	it('prüft jede Datei bei einem Zyklus genau einmal', () => {
		const { getDependencies, recheck, rechecked } = setup({
			a: ['b'],
			b: ['a'],
		});
		recheckAllInDependencyOrder(new Set(['a', 'b']), getDependencies, recheck);
		expect(rechecked).to.deep.equal(['b', 'a']);
	});

	it('prüft für eine geänderte Datei nur ihre vorgemerkten Abhängigkeiten', () => {
		const { getDependencies, recheck, rechecked } = setup({
			log: ['types', 'logic'],
			logic: ['types'],
		});
		const stale = new Set(['log', 'logic']);
		recheckStaleDependencies(stale, 'log', getDependencies, recheck);
		expect(rechecked).to.deep.equal(['logic']);
		expect([...stale]).to.deep.equal(['log']);
	});

	it('mischt nach einer Typänderung keine alten Importtypen', () => {
		const typesPath = join('/project', 'types.jul');
		const logicPath = join('/project', 'logic.jul');
		const logPath = join('/project', 'log.jul');
		const files: { [path: string]: string; } = {
			[typesPath]: 'State = [a: Integer]\n',
			[logicPath]: '(State) = import(§./types.jul§)\ngetA = (state: State) => state/a\n',
			[logPath]: '(State) = import(§./types.jul§)\n(getA) = import(§./logic.jul§)\nstate: State = [a = 1 b = 2]\nresult = getA(state)\n',
		};
		const host = createInMemoryHost(files);
		const documents: ParsedDocuments = {};
		loadFile(logPath, documents, host);
		expect(documents[logPath]!.checked!.errors).to.have.length(1);

		// Feld b ergänzen, die Importeure in ungünstiger Reihenfolge vormerken
		files[typesPath] = 'State = [a: Integer b: Integer]\n';
		delete documents[typesPath];
		loadFile(typesPath, documents, host);
		const stale = new Set([logPath, logicPath]);
		recheckAllInDependencyOrder(
			stale,
			path => documents[path]?.dependencies?.map(dependency => dependency.fullPath) ?? [],
			path => recheckFile(documents[path]!, documents, host));
		expect(documents[logPath]!.checked!.errors.map(error => error.message)).to.deep.equal([]);
	});
});
