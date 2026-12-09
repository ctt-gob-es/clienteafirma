/* Copyright (C) 2011 [Gobierno de Espana]
 * This file is part of "Cliente @Firma".
 * "Cliente @Firma" is free software; you can redistribute it and/or modify it under the terms of:
 *   - the GNU General Public License as published by the Free Software Foundation;
 *     either version 2 of the License, or (at your option) any later version.
 *   - or The European Software License; either version 1.1 or (at your option) any later version.
 * You may contact the copyright holder at: soporte.afirma@seap.minhap.es
 */

package es.gob.afirma.standalone.configurator.common;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.util.logging.Logger;

import es.gob.afirma.core.misc.Platform;

/** Utilidades para preparar CertUtil en la integracion con Firefox. */
public final class FirefoxCertUtil {

	private static final Logger LOGGER = Logger.getLogger("es.gob.afirma"); //$NON-NLS-1$

	public static final String WINDOWS_DIRECTORY = "certutil"; //$NON-NLS-1$
	public static final String WINDOWS_EXECUTABLE = "certutil.exe"; //$NON-NLS-1$
	public static final String WINDOWS_RESOURCE = "/windows/certutil.windows.zip"; //$NON-NLS-1$

	public static final String LINUX_DIRECTORY = "certutil"; //$NON-NLS-1$
	public static final String LINUX_EXECUTABLE = "certutil"; //$NON-NLS-1$
	public static final String LINUX_RESOURCE = "/linux/certutil.linux.zip"; //$NON-NLS-1$

	private static final String MACOS_X64_DIRECTORY = "certutil-x64"; //$NON-NLS-1$
	private static final String MACOS_ARM64_DIRECTORY = "certutil-arm64"; //$NON-NLS-1$
	private static final String MACOS_EXECUTABLE = "certutil"; //$NON-NLS-1$
	private static final String MACOS_X64_RESOURCE = "/osx/certutil.osx.x64.zip"; //$NON-NLS-1$
	private static final String MACOS_ARM64_RESOURCE = "/osx/certutil.osx.arm64.zip"; //$NON-NLS-1$
	private static final String SYSTEM_ARM64_CHECK = "hw.optional.arm64"; //$NON-NLS-1$

	private FirefoxCertUtil() {
		// No instanciable.
	}

	/**
	 * Descomprime CertUtil para Windows si todavia no existe el directorio de destino.
	 * @param targetDir Directorio donde se preparara CertUtil.
	 * @return Ejecutable de CertUtil.
	 * @throws IOException Cuando ocurre un error al descomprimir.
	 */
	public static File prepareWindowsCertUtil(final File targetDir) throws IOException {
		final File certUtilDir = new File(targetDir, WINDOWS_DIRECTORY);
		if (!certUtilDir.exists()) {
			ConfiguratorUtil.uncompressResource(WINDOWS_RESOURCE, targetDir);
		}
		return new File(certUtilDir, WINDOWS_EXECUTABLE);
	}

	/**
	 * Descomprime CertUtil para Linux.
	 * @param targetDir Directorio donde se preparara CertUtil.
	 * @return Ejecutable de CertUtil.
	 * @throws IOException Cuando ocurre un error al descomprimir.
	 */
	public static File prepareLinuxCertUtil(final File targetDir) throws IOException {
		ConfiguratorUtil.uncompressResource(LINUX_RESOURCE, targetDir);
		return new File(targetDir, LINUX_DIRECTORY + File.separator + LINUX_EXECUTABLE);
	}

	/**
	 * Descomprime CertUtil para macOS en la arquitectura detectada.
	 * @param appDir Directorio donde se preparara CertUtil.
	 * @return Ejecutable de CertUtil.
	 * @throws IOException Cuando ocurre un error al descomprimir.
	 */
	public static File prepareMacOSCertUtil(final File appDir) throws IOException {
		return prepareMacOSCertUtil(appDir, getCertUtilMachineType());
	}

	static File prepareMacOSCertUtil(final File appDir, final Platform.MACHINE machineType) throws IOException {
		final boolean arm64 = machineType == Platform.MACHINE.ARM64;
		final String certUtilDirName = arm64 ? MACOS_ARM64_DIRECTORY : MACOS_X64_DIRECTORY;
		final String certUtilResource = arm64 ? MACOS_ARM64_RESOURCE : MACOS_X64_RESOURCE;
		final File certUtilFile = new File(
				new File(appDir, certUtilDirName),
				MACOS_EXECUTABLE
		);
		if (!certUtilFile.isFile()) {
			ConfiguratorUtil.uncompressResource(certUtilResource, appDir);
		}
		return certUtilFile;
	}

	private static Platform.MACHINE getCertUtilMachineType() {
		try {
			final Process process = new ProcessBuilder(
					"/usr/sbin/sysctl", "-n", SYSTEM_ARM64_CHECK) //$NON-NLS-1$ //$NON-NLS-2$
					.redirectErrorStream(true)
					.start();
			try (final BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream()))) {
				final String result = reader.readLine();
				if (process.waitFor() == 0) {
					if ("1".equals(result)) { //$NON-NLS-1$
						return Platform.MACHINE.ARM64;
					}
					if ("0".equals(result)) { //$NON-NLS-1$
						return Platform.MACHINE.AMD64;
					}
				}
			}
		}
		catch (final IOException e) {
			LOGGER.warning("No se pudo consultar la arquitectura del sistema: " + e); //$NON-NLS-1$
		}
		catch (final InterruptedException e) {
			Thread.currentThread().interrupt();
			LOGGER.warning("Se interrumpio la consulta de la arquitectura del sistema: " + e); //$NON-NLS-1$
		}

		final Platform.MACHINE javaMachineType = Platform.getMachineType();
		if (javaMachineType == Platform.MACHINE.AMD64 || javaMachineType == Platform.MACHINE.ARM64) {
			return javaMachineType;
		}

		LOGGER.warning("No se pudo determinar la arquitectura; se utilizara CertUtil ARM64"); //$NON-NLS-1$
		return Platform.MACHINE.ARM64;
	}
}
