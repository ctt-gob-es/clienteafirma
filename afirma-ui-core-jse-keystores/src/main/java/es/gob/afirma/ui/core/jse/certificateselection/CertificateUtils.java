/* Copyright (C) 2011 [Gobierno de Espana]
 * This file is part of "Cliente @Firma".
 * "Cliente @Firma" is free software; you can redistribute it and/or modify it under the terms of:
 *   - the GNU General Public License as published by the Free Software Foundation;
 *     either version 2 of the License, or (at your option) any later version.
 *   - or The European Software License; either version 1.1 or (at your option) any later version.
 * You may contact the copyright holder at: soporte.afirma@seap.minhap.es
 */

package es.gob.afirma.ui.core.jse.certificateselection;

import java.awt.*;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.security.cert.CertificateEncodingException;
import java.security.cert.X509Certificate;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.List;
import java.util.logging.Logger;

import javax.swing.JOptionPane;

import es.gob.afirma.core.AOCancelledOperationException;
import es.gob.afirma.core.misc.AOFileUtils;
import es.gob.afirma.core.misc.AOUtil;
import es.gob.afirma.core.misc.Platform;
import es.gob.afirma.core.misc.Platform.OS;
import es.gob.afirma.core.ui.AOUIFactory;
import es.gob.afirma.core.ui.GenericFileFilter;
import es.gob.afirma.ui.core.jse.JSEUIManager;

/** Funciones de utilidad del di&aacute;logo de selecci&oacute;n de certificados. */
public final class CertificateUtils {

	private static final Logger LOGGER = Logger.getLogger("es.gob.afirma"); //$NON-NLS-1$

	private static final String CERTIFICATE_DEFAULT_EXTENSION = ".cer"; //$NON-NLS-1$

    private CertificateUtils() {
        // No permitimos la instanciacion
    }


	/** Abre un certificado con la aplicaci&oacute;n por defecto del sistema. Si no
	 * puede hacerlo, permite que el usuario lo almacene en la ruta que desee.
	 * @param parent Componente padre sobre el que se muestran los di&aacute;logos.
	 * @param certificate Certificado que deseamos abrir. */
	public static void openCert(final Component parent, final X509Certificate certificate) {

		// Guardamos el certificado en un fichero temporal en disco para abrirlo
		File certFile;
		try {
			certFile = createTempFile(certificate.getEncoded(), CERTIFICATE_DEFAULT_EXTENSION);
		}
		catch (final Exception e) {
			certFile = null;

		}

		// Si se pudo guardar el certificado en un temporal, intentamos abrirlo
		if (certFile != null) {
			LOGGER.info("Se van a visualizar los datos del certificado con numero de serie: " + AOUtil.hexify(certificate.getSerialNumber().toByteArray(), false));  //$NON-NLS-1$

			// Si estamos en macOS, tratamos de abrir el certificado mediante QuickLook con un script
			if (Platform.getOS() == OS.MACOSX) {
				try {
					runMacOsScript("qlmanage -p " + certFile.getAbsolutePath().replace(" ", "\\ ")); //$NON-NLS-1$ //$NON-NLS-2$ //$NON-NLS-3$
					return;
				}
				catch (final Exception e) {
					LOGGER.warning("No ha sido posible abrir el certificado mediante QuickLook: " + e); //$NON-NLS-1$
				}
			}
			// En el resto de sistemas, usaremos la aplicación por defecto del sistema
			else {
				try {
					Desktop.getDesktop().open(certFile);
					return;
				}
				catch (final Exception e) {
					LOGGER.warning("No ha sido posible abrir el certificado: " + e); //$NON-NLS-1$
				}
			}
		}

		// Si no podemos abrirlo, ofrecemos al usuario el poder guardarlo en disco
		try {
			LOGGER.info("Se va a guardar en disco el certificado con numero de serie: " + AOUtil.hexify(certificate.getSerialNumber().toByteArray(), false));  //$NON-NLS-1$
	    	AOUIFactory.getSaveDataToFile(
    			certificate.getEncoded(),
    			CertificateSelectionDialogMessages.getString("CertificateUtils.1"),  //$NON-NLS-1$
    			null,
    			CertificateSelectionDialogMessages.getString("CertificateUtils.5") + CERTIFICATE_DEFAULT_EXTENSION, //$NON-NLS-1$
    			Collections.singletonList(
					new GenericFileFilter(
						new String[] { CERTIFICATE_DEFAULT_EXTENSION },
						CertificateSelectionDialogMessages.getString("CertificateUtils.3") //$NON-NLS-1$
					)
				),
    			parent
			);
		}
		catch (final IOException e) {
			new JSEUIManager().showConfirmDialog(
				parent,
				CertificateSelectionDialogMessages.getString("CertificateUtils.2"), //$NON-NLS-1$
				CertificateSelectionDialogMessages.getString("CertificateUtils.3"), //$NON-NLS-1$
				JOptionPane.CLOSED_OPTION,
				JOptionPane.ERROR_MESSAGE
			);
		}
		catch (final CertificateEncodingException e) {
			new JSEUIManager().showConfirmDialog(
				parent,
				CertificateSelectionDialogMessages.getString("CertificateUtils.4"), //$NON-NLS-1$
				CertificateSelectionDialogMessages.getString("CertificateUtils.3"), //$NON-NLS-1$
				JOptionPane.CLOSED_OPTION,
				JOptionPane.ERROR_MESSAGE
			);
		}
		catch(final AOCancelledOperationException e) {
			// El usuario ha cancelado la operacion, no hacemos nada
		}
	}


    private static File createTempFile(final byte[] data, final String suffix) throws IOException {

    	final File tempFile = AOFileUtils.createTempFileWithBasicPermissions("afirma", suffix, null); //$NON-NLS-1$
    	tempFile.deleteOnExit();
		try (final OutputStream fos = new FileOutputStream(tempFile)) {
			fos.write(data);
		}
    	return tempFile;
    }


	/**
	 * Indica si un certificado est&aacute; fuera de su periodo de vigencia.
	 * @param cert Certificado a comprobar.
	 * @return {@code true} si el certificado est&aacute;caducado o a&uacute;n no es v&aacute;lido,
	 * {@code false} en caso contrario.
	 */
	static boolean isExpired(final X509Certificate cert) {
		final long currentDate = new Date().getTime();
		return currentDate >= cert.getNotAfter().getTime() || currentDate <= cert.getNotBefore().getTime();
	}


	/**
	 * Ejecuta una sentencia de macOS a modo de script.
	 * @param script Texto del script.
	 * @return Texto devuelto por el script o {@code null} si no se devolvi&oacute; nada.
	 * @throws IOException Cuando falla la ejecuci&oacute;n del script.
	 * @throws InterruptedException Cuando finaliza inesperadamente la ejecuci&oacute;n del script.
	 */
	private static String runMacOsScript(final String script) throws IOException, InterruptedException {

		final String scriptText = "do shell script \"" + script + "\""; //$NON-NLS-1$ //$NON-NLS-2$

		final List<String> params = new ArrayList<>();
		params.add("/usr/bin/osascript"); //$NON-NLS-1$
		params.add("-e"); //$NON-NLS-1$
		params.add(scriptText);

		LOGGER.info("Ejecutando shell script: " + scriptText); //$NON-NLS-1$

		final ProcessBuilder processBuilder = new ProcessBuilder(params);
		final Process process = processBuilder.start();
		final int processResult = process.waitFor();
		if (processResult != 0) {
			byte[] errorOutput = null;
			try (final InputStream errorStream = process.getErrorStream()) {
				errorOutput = AOUtil.getDataFromInputStream(errorStream);
			}
			LOGGER.warning("El script finalizo con un error y la salida : " + ( //$NON-NLS-1$
					errorOutput != null ? new String(errorOutput) : "")); //$NON-NLS-1$
			throw new IOException("La ejecucion del script devolvio el codigo de finalizacion: " + processResult); //$NON-NLS-1$
		}

		byte[] output = null;
		try (final InputStream standardStream = process.getInputStream()) {
			output = AOUtil.getDataFromInputStream(standardStream);
		}

		return output != null ? new String(output, "utf-8") : null; //$NON-NLS-1$
	}
}