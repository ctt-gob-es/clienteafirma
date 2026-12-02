/* Copyright (C) 2026 [Gobierno de Espana]
 * This file is part of "Cliente @Firma".
 * "Cliente @Firma" is free software; you can redistribute it and/or modify it under the terms of:
 *   - the GNU General Public License as published by the Free Software Foundation;
 *     either version 2 of the License, or (at your option) any later version.
 *   - or The European Software License; either version 1.1 or (at your option) any later version.
 * You may contact the copyright holder at: soporte.afirma@seap.minhap.es
 */

package es.gob.afirma.standalone.ui.tasks;

import org.junit.Assert;
import org.junit.Assume;
import org.junit.Test;

import es.gob.afirma.core.misc.Platform;
import es.gob.afirma.core.prefs.KeyStorePreferencesManager;
import es.gob.afirma.keystores.AOKeyStore;
import es.gob.afirma.standalone.configurator.common.PreferencesManager;
import es.gob.afirma.standalone.configurator.common.PreferencesManager.PreferencesSource;

/** Pruebas de selecci&oacute;n de almac&eacute;n de precarga en {@link LoadKeystoreTask}. */
public final class TestLoadKeystoreTask {

	/** Comprueba que {@link LoadKeystoreTask#isOsKeyStore(AOKeyStore)} reconoce {@code MOZ_UNI_WITH_OS}
	 * y excluye almacenes en fichero o tarjeta. */
	@SuppressWarnings("static-method")
	@Test
	public void testIsOsKeyStore() {
		Assert.assertTrue(LoadKeystoreTask.isOsKeyStore(AOKeyStore.WINDOWS));
		Assert.assertTrue(LoadKeystoreTask.isOsKeyStore(AOKeyStore.APPLE));
		Assert.assertTrue(LoadKeystoreTask.isOsKeyStore(AOKeyStore.SHARED_NSS));
		Assert.assertTrue(LoadKeystoreTask.isOsKeyStore(AOKeyStore.MOZ_UNI));
		Assert.assertTrue(LoadKeystoreTask.isOsKeyStore(AOKeyStore.MOZ_UNI_WITH_OS));

		Assert.assertFalse(LoadKeystoreTask.isOsKeyStore(AOKeyStore.PKCS12));
		Assert.assertFalse(LoadKeystoreTask.isOsKeyStore(AOKeyStore.PKCS11));
		Assert.assertFalse(LoadKeystoreTask.isOsKeyStore(AOKeyStore.DNIEJAVA));
		Assert.assertFalse(LoadKeystoreTask.isOsKeyStore(null));
	}

	/** Comprueba que en Linux no se precarga especulativamente un almac&eacute;n NSS antes de conocer
	 * el almac&eacute;n solicitado por el navegador, pero s&iacute; se respeta cuando el usuario fuerza
	 * un almac&eacute;n NSS por defecto o recuerda una selecci&oacute;n previa. */
	@SuppressWarnings("static-method")
	@Test
	public void testLinuxPreloadBehavior() {
		Assume.assumeTrue(Platform.OS.LINUX.equals(Platform.getOS()));

		final String origUseDefaultUser = PreferencesManager.get(
			PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS,
			PreferencesSource.USER
		);
		final String origDefaultStoreUser = PreferencesManager.get(
			PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE,
			PreferencesSource.USER
		);
		final String origLastSelected = KeyStorePreferencesManager.getLastSelectedKeystore();

		try {
			KeyStorePreferencesManager.setLastSelectedKeystore(""); //$NON-NLS-1$

			// Caso 1: sin forzar almacen por defecto -> no debe precargar NSS especulativamente en Linux
			PreferencesManager.putBoolean(
				PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS,
				false
			);
			final LoadKeystoreTask skippedTask = new LoadKeystoreTask();
			Assert.assertNull(
				"En Linux sin almacen forzado no debe precargarse NSS especulativamente", //$NON-NLS-1$
				skippedTask.getAOKeyStore()
			);
			// Ejecutar run() cuando keystore == null debe retornar limpiamente sin cargar gestor ni lanzar excepcion
			skippedTask.run();
			Assert.assertNull(skippedTask.getKeyStoreManager());
			Assert.assertNull(skippedTask.getException());

			// Caso 2: forzando almacen por defecto ("default") -> debe precargar SHARED_NSS
			PreferencesManager.putBoolean(
				PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS,
				true
			);
			PreferencesManager.put(
				PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE,
				PreferencesManager.VALUE_KEYSTORE_DEFAULT
			);
			Assert.assertEquals(
				AOKeyStore.SHARED_NSS,
				new LoadKeystoreTask().getAOKeyStore()
			);

			// Caso 3: forzando MOZ_UNI -> debe normalizar a MOZ_UNI_WITH_OS
			PreferencesManager.put(
				PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE,
				AOKeyStore.MOZ_UNI.getName()
			);
			Assert.assertEquals(
				AOKeyStore.MOZ_UNI_WITH_OS,
				new LoadKeystoreTask().getAOKeyStore()
			);

			// Caso 4: forzando PKCS#12 o PKCS#11 -> no debe caer a SHARED_NSS
			PreferencesManager.put(
				PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE,
				AOKeyStore.PKCS12.getName()
			);
			Assert.assertNull(
				"Con PKCS#12 forzado no debe precargarse SHARED_NSS", //$NON-NLS-1$
				new LoadKeystoreTask().getAOKeyStore()
			);
			PreferencesManager.put(
				PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE,
				AOKeyStore.PKCS11.getName()
			);
			Assert.assertNull(
				"Con PKCS#11 forzado no debe precargarse SHARED_NSS", //$NON-NLS-1$
				new LoadKeystoreTask().getAOKeyStore()
			);

			// Caso 5: ultimo almacen seleccionado no vacio (almacen OS frente a almacen no OS)
			PreferencesManager.putBoolean(
				PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS,
				false
			);
			KeyStorePreferencesManager.setLastSelectedKeystore(AOKeyStore.SHARED_NSS.getName());
			Assert.assertEquals(
				AOKeyStore.SHARED_NSS,
				new LoadKeystoreTask().getAOKeyStore()
			);
			KeyStorePreferencesManager.setLastSelectedKeystore(AOKeyStore.PKCS12.getName());
			Assert.assertNull(
				"Con ultimo almacen PKCS#12 no debe precargarse SHARED_NSS", //$NON-NLS-1$
				new LoadKeystoreTask().getAOKeyStore()
			);
		}
		finally {
			if (origUseDefaultUser == null) {
				PreferencesManager.remove(
					PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS
				);
			}
			else {
				PreferencesManager.putBoolean(
					PreferencesManager.PREFERENCE_USE_DEFAULT_STORE_IN_BROWSER_CALLS,
					Boolean.parseBoolean(origUseDefaultUser)
				);
			}
			if (origDefaultStoreUser == null) {
				PreferencesManager.remove(
					PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE
				);
			}
			else {
				PreferencesManager.put(
					PreferencesManager.PREFERENCE_KEYSTORE_DEFAULT_STORE,
					origDefaultStoreUser
				);
			}
			KeyStorePreferencesManager.setLastSelectedKeystore(origLastSelected);
		}
	}
}
