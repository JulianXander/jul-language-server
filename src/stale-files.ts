/**
 * Neu-Prüfen vorgemerkter Dateien in Abhängigkeitsreihenfolge.
 *
 * Ändert sich eine Datei, sind alle ihre (transitiven) Importeure mit dem alten Stand ihrer
 * Importtypen geprüft. recheckFile prüft bereits geprüfte Abhängigkeiten nicht nach, eine Datei
 * sieht also genau den Stand, den ihre Importe beim Prüfen haben. Kommt ein Importeur vor einer
 * vorgemerkten Datei dran, die er importiert, mischt er neue und alte Typen und behält die falschen
 * Diagnostics, bis er selbst geändert wird (Fund 16 im yugioh-Projekt). Die Reihenfolge der
 * Vormerkung hilft nicht: Sie folgt der Breitensuche über die Importeure, und eine neu geparste
 * Datei rutscht im Abhängigkeitsgraphen ans Ende.
 */

/**
 * Prüft path neu, falls vorgemerkt, vorher rekursiv die vorgemerkten Dateien, die path importiert.
 * Eine Datei wird vor der Rekursion ausgetragen, das schützt vor Zyklen.
 */
export function recheckInDependencyOrder(
	stale: Set<string>,
	path: string,
	getDependencies: (path: string) => string[],
	recheck: (path: string) => void,
): void {
	if (!stale.delete(path)) {
		return;
	}
	recheckStaleDependencies(stale, path, getDependencies, recheck);
	recheck(path);
}

/**
 * Prüft die vorgemerkten Dateien neu, die path (transitiv) importiert, path selbst nicht. Für eine
 * Datei, die gleich ohnehin neu geprüft wird (geänderter Editor-Inhalt).
 */
export function recheckStaleDependencies(
	stale: Set<string>,
	path: string,
	getDependencies: (path: string) => string[],
	recheck: (path: string) => void,
): void {
	getDependencies(path).forEach(dependencyPath => {
		recheckInDependencyOrder(stale, dependencyPath, getDependencies, recheck);
	});
}

/**
 * Prüft alle vorgemerkten Dateien neu, jede nach den vorgemerkten Dateien, die sie importiert.
 */
export function recheckAllInDependencyOrder(
	stale: Set<string>,
	getDependencies: (path: string) => string[],
	recheck: (path: string) => void,
): void {
	[...stale].forEach(path => {
		recheckInDependencyOrder(stale, path, getDependencies, recheck);
	});
}
