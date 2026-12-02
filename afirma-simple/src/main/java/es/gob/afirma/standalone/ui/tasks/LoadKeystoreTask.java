package es.gob.afirma.standalone.ui.tasks;

import java.util.logging.Level;
import java.util.logging.Logger;

import javax.security.auth.callback.PasswordCallback;

import es.gob.afirma.core.misc.Platform;
import es.gob.afirma.core.prefs.KeyStorePreferencesManager;
import es.gob.afirma.keystores.AOKeyStore;
import es.gob.afirma.keystores.AOKeyStoreManager;
import es.gob.afirma.keystores.AOKeyStoreManagerFactory;
import es.gob.afirma.standalone.SimpleKeyStoreManager;
import es.gob.afirma.standalone.configurator.common.PreferencesManager;

public class LoadKeystoreTask extends Thread{

	private static final Logger LOGGER = Logger.getLogger("es.gob.afirma"); //$NON-NLS-1$

	private volatile AOKeyStoreManager keyStoreManager;

	private final AOKeyStore keystore;

	private volatile Exception exception;

	/**
	 * Construye la tarea seleccionando ya cu&aacute;l es el almac&eacute;n por defecto que
	 * se cargar&aacute;.
	 */
	public LoadKeystoreTask() {

		// Comprobamos cual fue el ultimo almacen utilizado y si habia alguno establecido por defecto
		final String lastSelectedKeyStore = KeyStorePreferencesManager.getLastSelectedKeystore();
		final boolean useDefaultStore = PreferencesManager.getBoolean(PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS);
		final Platform.OS os = Platform.getOS();
		AOKeyStore resolvedKeystore = null;

		// Si hay marcado un almacen como el ultimo seleccionado, lo usamos (este es el caso en el que se llaman
		// varias operaciones de firma dentro de la misma invocacion a la aplicacion)
		if (lastSelectedKeyStore != null && !lastSelectedKeyStore.isEmpty()) {
			final AOKeyStore lastKs = SimpleKeyStoreManager.getLastSelectedKeystore();
			if (isOsKeyStore(lastKs)) {
				resolvedKeystore = lastKs;
			}
			else {
				LOGGER.info("Se omite precarga en segundo plano para el ultimo almacen seleccionado: " + lastSelectedKeyStore); //$NON-NLS-1$
			}
		}
		// Si no, si el usuario definio un almacen por defecto para usarlo en las llamadas a la aplicacion, lo usamos
		else if (useDefaultStore) {
			final String defaultStore = PreferencesManager.get(PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE);
			if (PreferencesManager.VALUE_KEYSTORE_DEFAULT.equals(defaultStore)) {
				resolvedKeystore = AOKeyStore.getDefaultKeyStoreTypeByOs(os);
			}
			else if (AOKeyStore.PKCS12.getName().equals(defaultStore)
				|| AOKeyStore.PKCS11.getName().equals(defaultStore)) {
				LOGGER.info("Se omite precarga en segundo plano para almacen en fichero/tarjeta configurado: " + defaultStore); //$NON-NLS-1$
			}
			else if (defaultStore == null || defaultStore.isEmpty()) {
				LOGGER.warning("useDefaultStoreInBrowserCalls activo pero defaultKeystore no esta definido; se omite precarga"); //$NON-NLS-1$
			}
			else {
				final AOKeyStore defaultKs = SimpleKeyStoreManager.getKeyStore(defaultStore, true);
				if (isOsKeyStore(defaultKs)) {
					resolvedKeystore = defaultKs;
				}
				else {
					LOGGER.info("Se omite precarga en segundo plano para el almacen por defecto configurado: " + defaultStore); //$NON-NLS-1$
				}
			}
		}
		// En Windows y macOS podemos precargar especulativamente el almacen del SO sin interferir con NSS.
		// En Linux/Solaris tanto SHARED_NSS como MOZ_UNI inicializan la misma biblioteca libsoftokn3,
		// por lo que no se debe precargar un almacen NSS antes de conocer cual solicita el navegador.
		else if (!Platform.OS.LINUX.equals(os) && !Platform.OS.SOLARIS.equals(os)) {
			resolvedKeystore = AOKeyStore.getDefaultKeyStoreTypeByOs(os);
		}
		else {
			LOGGER.info("En " + os + " se omite la precarga especulativa de NSS hasta conocer el almacen solicitado por el navegador"); //$NON-NLS-1$ //$NON-NLS-2$
		}

		this.keystore = resolvedKeystore;
	}

    @Override
    public void run() {

    	if (this.keystore == null) {
    		LOGGER.info("LoadKeystoreTask finalizado sin precarga porque no se selecciono ningun almacen precargable"); //$NON-NLS-1$
    		return;
    	}

    	LOGGER.info("Iniciando hilo para la carga de almacen: " + this.keystore.getName()); //$NON-NLS-1$

    	try {
    		final PasswordCallback pwc = this.keystore.getStorePasswordCallback(null);

    		this.keyStoreManager = AOKeyStoreManagerFactory.getAOKeyStoreManager(this.keystore, // Store
					null, // Lib
					null, // Description
					pwc, // PasswordCallback
					null // Parent
					);
    	} catch (final Exception e) {
    		LOGGER.log(Level.SEVERE, "Error al cargar almacen de claves en segundo plano: " + this.keystore.getName(), e); //$NON-NLS-1$
    		this.exception = e;
    	}

    }

    /**
     * Devuelve el gestor de almac&eacute;n configurado una vez se ha cargado. Este m&eacute;todo
     * devolver&aacute; {@code null} si el hilo no se ha ejecutado o no ha terminado.
     * @return Gestor de almac&eacute;n o {@code null} si no se ha cargado a&uacute;n.
     */
	public AOKeyStoreManager getKeyStoreManager() {
		return this.keyStoreManager;
	}

	/**
     * Devuelve el tipo de almac&eacute;n configurado.
     * @return Tipo de almac&eacute;n.
     */
	public AOKeyStore getAOKeyStore() {
		return this.keystore;
	}

	/**
	 * Devuelve la excepci&oacute;n producida al cargarse el gestor de almac&eacute;n de claves
	 * en caso de producirse.
	 * @return Excepci&oacute;n producida durante la carga del almac&eacute;n o {@code null} si
	 * a&uacute;n no ha terminado la cargar del almac&eacute;n o si se produjo alguna al cargarse.
	 */
	public Exception getException() {
		return this.exception;
	}

	/**
	 * Devuelve true si es un almac&eacute;n que pertenece a alg&uacute;n sistema operativo.
	 * @param aoks Almac&eacute;n a comprobar.
	 * @return true en caso de que pertenezca a un sistema operativo, false en caso contrario.
	 */
    public static boolean isOsKeyStore(final AOKeyStore aoks) {
		if (AOKeyStore.WINDOWS.equals(aoks)
			|| AOKeyStore.APPLE.equals(aoks)
			|| AOKeyStore.SHARED_NSS.equals(aoks)
			|| AOKeyStore.MOZ_UNI.equals(aoks)
			|| AOKeyStore.MOZ_UNI_WITH_OS.equals(aoks)) {
			return true;
		}
		return false;
    }

}
