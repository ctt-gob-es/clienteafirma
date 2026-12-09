package es.gob.afirma.standalone.configurator.common;

import es.gob.afirma.core.misc.LoggerUtil;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.nio.file.attribute.PosixFilePermission;
import java.util.HashSet;
import java.util.Set;
import java.util.logging.Level;
import java.util.logging.Logger;

public class UnixUtils {

	private static final Logger LOGGER = Logger.getLogger("es.gob.afirma"); //$NON-NLS-1$

	/**
	 * Da permisos de ejecuci&oacute;n a todos los ficheros de un directorio dado.
	 * @param dir Directorio al que dar permiso.
	 */
	public static void addExecPermissionsToAllFilesOnDirectory(final File dir) {

		String[] files;
		if (dir == null || !dir.isDirectory() || (files = dir.list()) == null) {
			LOGGER.warning("El directorio proporcionado no es válido o no pudo leerse: " + LoggerUtil.getCleanUserHomePath(dir.getAbsolutePath())); //$NON-NLS-1$
			return;
		}

		final Set<PosixFilePermission> perms = new HashSet<>();
		perms.add(PosixFilePermission.OWNER_EXECUTE);
		perms.add(PosixFilePermission.GROUP_EXECUTE);
		perms.add(PosixFilePermission.OTHERS_EXECUTE);
		perms.add(PosixFilePermission.OWNER_READ);
		perms.add(PosixFilePermission.GROUP_READ);
		perms.add(PosixFilePermission.OTHERS_READ);

		for (final File fileEntry : dir.listFiles()) {
			try {
				Files.setPosixFilePermissions(fileEntry.toPath(), perms);
			}
			catch (final Exception e) {
				LOGGER.log(Level.WARNING,
						"No se ha podido dar permisos completos al fichero " //$NON-NLS-1$
								+ LoggerUtil.getCleanUserHomePath(fileEntry.getAbsolutePath()),
						e
				);
			}
		}
	}

	/**
	 * Concede permisos POSIX completos a un fichero para todos los usuarios.
	 * @param f Fichero al que se le conceden permisos.
	 */
	public static void addAllPermissionsToFile(final File f) {
		final Set<PosixFilePermission> perms = new HashSet<>();
		perms.add(PosixFilePermission.OWNER_EXECUTE);
		perms.add(PosixFilePermission.GROUP_EXECUTE);
		perms.add(PosixFilePermission.OTHERS_EXECUTE);
		perms.add(PosixFilePermission.OWNER_READ);
		perms.add(PosixFilePermission.GROUP_READ);
		perms.add(PosixFilePermission.OTHERS_READ);
		perms.add(PosixFilePermission.OWNER_WRITE);
		perms.add(PosixFilePermission.GROUP_WRITE);
		perms.add(PosixFilePermission.OTHERS_WRITE);
		try {
			Files.setPosixFilePermissions(
				Paths.get(f.getAbsolutePath()),
				perms
			);
		}
		catch (final Exception e) {
			LOGGER.log(Level.WARNING,
					"No se ha podido dar permisos completos al fichero " //$NON-NLS-1$
							+ LoggerUtil.getCleanUserHomePath(f.getAbsolutePath()),
					e
			);
		}
	}

	/**
	 * Concede permisos POSIX completos a un fichero para el propietario.
	 * @param f Fichero al que se le conceden permisos.
	 */
	public static void addAllOwnerPermissionsToFile(final File f) {
		final Set<PosixFilePermission> perms = new HashSet<>();
		perms.add(PosixFilePermission.OWNER_EXECUTE);
		perms.add(PosixFilePermission.OWNER_READ);
		perms.add(PosixFilePermission.OWNER_WRITE);
		try {
			Files.setPosixFilePermissions(
					Paths.get(f.getAbsolutePath()),
					perms
			);
		}
		catch (final Exception e) {
			LOGGER.warning(
					"No se ha podido dar permiso de ejecucion a '" + LoggerUtil.getCleanUserHomePath(f.getAbsolutePath()) + "': " + e//$NON-NLS-1$ //$NON-NLS-2$
			);
		}
	}
}