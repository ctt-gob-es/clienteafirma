/* Copyright (C) 2026 [Gobierno de Espana]
 * This file is part of "Cliente @Firma".
 * "Cliente @Firma" is free software; you can redistribute it and/or modify it under the terms of:
 *   - the GNU General Public License as published by the Free Software Foundation;
 *     either version 2 of the License, or (at your option) any later version.
 *   - or The European Software License; either version 1.1 or (at your option) any later version.
 * You may contact the copyright holder at: soporte.afirma@seap.minhap.es
 */

package es.gob.afirma.keystores.mozilla;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.security.Provider;

import org.junit.Assert;
import org.junit.Test;

import es.gob.afirma.core.misc.Platform;
import es.gob.afirma.keystores.AOKeyStore;
import es.gob.afirma.keystores.AOKeyStoreManager;
import es.gob.afirma.keystores.AOKeyStoreManagerFactory;
import es.gob.afirma.keystores.AggregatedKeyStoreManager;

/** Pruebas de aislamiento de almacenes NSS (SHARED_NSS frente a MOZ_UNI) en {@link NssKeyStoreManager}. */
public final class TestNssKeyStoreIsolation {

	private static final class DummyNssProvider extends Provider {
		private static final long serialVersionUID = 1L;
		DummyNssProvider(final String name) {
			super(name, 1.0d, "Dummy NSS provider for unit tests"); //$NON-NLS-1$
		}
	}

	private static final class DummyAggregatedKeyStoreManager extends AggregatedKeyStoreManager {
		DummyAggregatedKeyStoreManager(final AOKeyStore type) {
			setKeyStoreType(type);
		}
	}

	/** Comprueba que el constructor asigna el tipo de almac&eacute;n correspondiente al par&aacute;metro {@code sharedNss}. */
	@SuppressWarnings("static-method")
	@Test
	public void testConstructorSetsMatchingKeyStoreType() {
		final NssKeyStoreManager sharedKsm = new NssKeyStoreManager(null, true);
		Assert.assertEquals(AOKeyStore.SHARED_NSS, sharedKsm.getType());

		final NssKeyStoreManager mozKsm = new NssKeyStoreManager(null, false);
		Assert.assertEquals(AOKeyStore.MOZ_UNI, mozKsm.getType());
	}

	/** Comprueba que {@code getNssProvider} rechaza cambiar entre {@code MOZ_UNI} y {@code SHARED_NSS}
	 * dentro de la misma JVM en lugar de devolver silenciosamente el proveedor del almac&eacute;n contrario.
	 * @throws Exception En cualquier error de reflexi&oacute;n. */
	@SuppressWarnings("static-method")
	@Test
	public void testGetNssProviderRejectsCrossStoreMismatch() throws Exception {
		final Field providerField = NssKeyStoreManager.class.getDeclaredField("nssProvider"); //$NON-NLS-1$
		providerField.setAccessible(true);
		final Field initializedField = NssKeyStoreManager.class.getDeclaredField("initializedUseSharedNss"); //$NON-NLS-1$
		initializedField.setAccessible(true);
		final Method getNssProvider = NssKeyStoreManager.class.getDeclaredMethod(
			"getNssProvider", boolean.class, boolean.class //$NON-NLS-1$
		);
		getNssProvider.setAccessible(true);

		final Object originalProvider = providerField.get(null);
		final Object originalInitialized = initializedField.get(null);

		try {
			// Caso 1: inicializado inicialmente como MOZ_UNI (useSharedNss = false)
			final Provider mozDummy = new DummyNssProvider("SunPKCS11-TestMoz"); //$NON-NLS-1$
			providerField.set(null, mozDummy);
			initializedField.set(null, Boolean.FALSE);

			Assert.assertNull(
				"No debe reutilizar el proveedor de MOZ_UNI cuando se solicita SHARED_NSS", //$NON-NLS-1$
				getNssProvider.invoke(null, Boolean.TRUE, Boolean.FALSE)
			);
			Assert.assertNull(
				"No debe permitir cambiar a SHARED_NSS ni siquiera con forceReset=true", //$NON-NLS-1$
				getNssProvider.invoke(null, Boolean.TRUE, Boolean.TRUE)
			);
			final Provider sameMoz = (Provider) getNssProvider.invoke(null, Boolean.FALSE, Boolean.FALSE);
			Assert.assertNotNull(sameMoz);
			Assert.assertEquals("SunPKCS11-TestMoz", sameMoz.getName()); //$NON-NLS-1$

			// Caso 2: inicializado inicialmente como SHARED_NSS (useSharedNss = true)
			final Provider sharedDummy = new DummyNssProvider("SunPKCS11-TestShared"); //$NON-NLS-1$
			providerField.set(null, sharedDummy);
			initializedField.set(null, Boolean.TRUE);

			Assert.assertNull(
				"No debe reutilizar el proveedor de SHARED_NSS cuando se solicita MOZ_UNI", //$NON-NLS-1$
				getNssProvider.invoke(null, Boolean.FALSE, Boolean.FALSE)
			);
			Assert.assertNull(
				"No debe permitir cambiar a MOZ_UNI ni siquiera con forceReset=true", //$NON-NLS-1$
				getNssProvider.invoke(null, Boolean.FALSE, Boolean.TRUE)
			);
			final Provider sameShared = (Provider) getNssProvider.invoke(null, Boolean.TRUE, Boolean.FALSE);
			Assert.assertNotNull(sameShared);
			Assert.assertEquals("SunPKCS11-TestShared", sameShared.getName()); //$NON-NLS-1$
		}
		finally {
			providerField.set(null, originalProvider);
			initializedField.set(null, originalInitialized);
		}
	}

	/** Comprueba que {@link AOKeyStoreManagerFactory} conserva el tipo exacto de almac&eacute;n
	 * ({@code MOZ_UNI}, {@code MOZ_UNI_WITH_OS}, {@code SHARED_NSS}), no cachea gestores sin
	 * {@code KeyStore} NSS inicializado, separa las cach&eacute;s de {@code MOZ_UNI} y
	 * {@code MOZ_UNI_WITH_OS}, y respeta {@link AOKeyStoreManagerFactory#FORCE_STORE_RESET}.
	 * @throws Exception En cualquier error de inicializaci&oacute;n o reflexi&oacute;n. */
	@SuppressWarnings("static-method")
	@Test
	public void testFactoryPreservesStoreTypeAndSeparatesMozCaches() throws Exception {
		final Field mozCacheField = AOKeyStoreManagerFactory.class.getDeclaredField("mozillaKeyStoreManager"); //$NON-NLS-1$
		mozCacheField.setAccessible(true);
		final Field mozWithOsCacheField = AOKeyStoreManagerFactory.class.getDeclaredField("mozillaWithOsKeyStoreManager"); //$NON-NLS-1$
		mozWithOsCacheField.setAccessible(true);

		final Object origMozCache = mozCacheField.get(null);
		final Object origMozWithOsCache = mozWithOsCacheField.get(null);
		final String origOnlyPkcs11 = System.getProperty(MozillaUnifiedKeyStoreManager.ONLY_PKCS11);
		final String origForceReset = System.getProperty(AOKeyStoreManagerFactory.FORCE_STORE_RESET);
		try {
			mozCacheField.set(null, null);
			mozWithOsCacheField.set(null, null);

			// Evita inicializar libsoftokn3 nativo durante la prueba de tipos y caches de fabrica
			System.setProperty(MozillaUnifiedKeyStoreManager.ONLY_PKCS11, Boolean.TRUE.toString());
			System.setProperty(AOKeyStoreManagerFactory.FORCE_STORE_RESET, Boolean.FALSE.toString());

			final AOKeyStoreManager moz1 = AOKeyStoreManagerFactory.getAOKeyStoreManager(
				AOKeyStore.MOZ_UNI, null, null, null, null
			);
			Assert.assertEquals(AOKeyStore.MOZ_UNI, moz1.getType());

			final AOKeyStoreManager mozWithOs = AOKeyStoreManagerFactory.getAOKeyStoreManager(
				AOKeyStore.MOZ_UNI_WITH_OS, null, null, null, null
			);
			Assert.assertEquals(AOKeyStore.MOZ_UNI_WITH_OS, mozWithOs.getType());
			Assert.assertNotSame(
				"MOZ_UNI y MOZ_UNI_WITH_OS no deben compartir la misma instancia", //$NON-NLS-1$
				moz1,
				mozWithOs
			);
			Assert.assertNull(
				"Un gestor MOZ_UNI sin KeyStore NSS inicializado no debe cachearse", //$NON-NLS-1$
				mozCacheField.get(null)
			);
			Assert.assertNull(
				"Un gestor MOZ_UNI_WITH_OS sin KeyStore NSS inicializado no debe cachearse", //$NON-NLS-1$
				mozWithOsCacheField.get(null)
			);

			if (Platform.OS.LINUX.equals(Platform.getOS())) {
				final AOKeyStoreManager shared = AOKeyStoreManagerFactory.getAOKeyStoreManager(
					AOKeyStore.SHARED_NSS, null, null, null, null
				);
				Assert.assertEquals(AOKeyStore.SHARED_NSS, shared.getType());
			}

			// Pre-poblamos ambas caches con instancias sinteticas distintas para verificar
			// acierto de cache independiente y borrado selectivo con FORCE_STORE_RESET=true
			final AggregatedKeyStoreManager cachedMoz = new DummyAggregatedKeyStoreManager(AOKeyStore.MOZ_UNI);
			final AggregatedKeyStoreManager cachedMozWithOs = new DummyAggregatedKeyStoreManager(AOKeyStore.MOZ_UNI_WITH_OS);
			mozCacheField.set(null, cachedMoz);
			mozWithOsCacheField.set(null, cachedMozWithOs);

			Assert.assertSame(
				"Con ForceReset=false MOZ_UNI debe devolver su instancia cacheada", //$NON-NLS-1$
				cachedMoz,
				AOKeyStoreManagerFactory.getAOKeyStoreManager(AOKeyStore.MOZ_UNI, null, null, null, null)
			);
			Assert.assertSame(
				"Con ForceReset=false MOZ_UNI_WITH_OS debe devolver su propia instancia cacheada", //$NON-NLS-1$
				cachedMozWithOs,
				AOKeyStoreManagerFactory.getAOKeyStoreManager(AOKeyStore.MOZ_UNI_WITH_OS, null, null, null, null)
			);

			// ForceReset=true debe invalidar solo la cache del almacen solicitado
			System.setProperty(AOKeyStoreManagerFactory.FORCE_STORE_RESET, Boolean.TRUE.toString());
			final AOKeyStoreManager mozReset = AOKeyStoreManagerFactory.getAOKeyStoreManager(
				AOKeyStore.MOZ_UNI, null, null, null, null
			);
			Assert.assertEquals(AOKeyStore.MOZ_UNI, mozReset.getType());
			Assert.assertNotSame(
				"Con ForceReset=true debe crearse una nueva instancia de MOZ_UNI", //$NON-NLS-1$
				cachedMoz,
				mozReset
			);
			Assert.assertNull(mozCacheField.get(null));
			Assert.assertSame(
				"Reiniciar MOZ_UNI no debe invalidar la cache de MOZ_UNI_WITH_OS", //$NON-NLS-1$
				cachedMozWithOs,
				mozWithOsCacheField.get(null)
			);

			final AOKeyStoreManager mozWithOsReset = AOKeyStoreManagerFactory.getAOKeyStoreManager(
				AOKeyStore.MOZ_UNI_WITH_OS, null, null, null, null
			);
			Assert.assertEquals(AOKeyStore.MOZ_UNI_WITH_OS, mozWithOsReset.getType());
			Assert.assertNotSame(
				"Con ForceReset=true debe crearse una nueva instancia de MOZ_UNI_WITH_OS", //$NON-NLS-1$
				cachedMozWithOs,
				mozWithOsReset
			);
			Assert.assertNull(mozWithOsCacheField.get(null));
		}
		finally {
			mozCacheField.set(null, origMozCache);
			mozWithOsCacheField.set(null, origMozWithOsCache);
			if (origOnlyPkcs11 == null) {
				System.clearProperty(MozillaUnifiedKeyStoreManager.ONLY_PKCS11);
			}
			else {
				System.setProperty(MozillaUnifiedKeyStoreManager.ONLY_PKCS11, origOnlyPkcs11);
			}
			if (origForceReset == null) {
				System.clearProperty(AOKeyStoreManagerFactory.FORCE_STORE_RESET);
			}
			else {
				System.setProperty(AOKeyStoreManagerFactory.FORCE_STORE_RESET, origForceReset);
			}
		}
	}
}
