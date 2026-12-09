/* Copyright (C) 2011 [Gobierno de Espana]
 * This file is part of "Cliente @Firma".
 * "Cliente @Firma" is free software; you can redistribute it and/or modify it under the terms of:
 *   - the GNU General Public License as published by the Free Software Foundation;
 *     either version 2 of the License, or (at your option) any later version.
 *   - or The European Software License; either version 1.1 of the License; or
 *     (at your option) any later version.
 * You may contact the copyright holder at: soporte.afirma@seap.minhap.es
 */

package es.gob.afirma.standalone.configurator.common;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.math.BigInteger;
import java.security.InvalidAlgorithmParameterException;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.security.KeyStore;
import java.security.KeyStore.PrivateKeyEntry;
import java.security.KeyStoreException;
import java.security.NoSuchAlgorithmException;
import java.security.NoSuchProviderException;
import java.security.PrivateKey;
import java.security.SecureRandom;
import java.security.Security;
import java.security.cert.Certificate;
import java.security.cert.CertificateException;
import java.security.cert.X509Certificate;
import java.security.spec.ECGenParameterSpec;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;

import org.bouncycastle.asn1.ASN1Sequence;
import org.bouncycastle.asn1.oiw.OIWObjectIdentifiers;
import org.bouncycastle.asn1.x500.X500Name;
import org.bouncycastle.asn1.x509.AlgorithmIdentifier;
import org.bouncycastle.asn1.x509.BasicConstraints;
import org.bouncycastle.asn1.x509.Extension;
import org.bouncycastle.asn1.x509.ExtendedKeyUsage;
import org.bouncycastle.asn1.x509.GeneralName;
import org.bouncycastle.asn1.x509.GeneralNames;
import org.bouncycastle.asn1.x509.KeyPurposeId;
import org.bouncycastle.asn1.x509.KeyUsage;
import org.bouncycastle.asn1.x509.SubjectPublicKeyInfo;
import org.bouncycastle.cert.X509ExtensionUtils;
import org.bouncycastle.cert.X509v3CertificateBuilder;
import org.bouncycastle.cert.jcajce.JcaX509CertificateConverter;
import org.bouncycastle.cert.jcajce.JcaX509CertificateHolder;
import org.bouncycastle.cert.jcajce.JcaX509ExtensionUtils;
import org.bouncycastle.cert.jcajce.JcaX509v3CertificateBuilder;
import org.bouncycastle.jce.provider.BouncyCastleProvider;
import org.bouncycastle.operator.ContentSigner;
import org.bouncycastle.operator.DigestCalculator;
import org.bouncycastle.operator.OperatorCreationException;
import org.bouncycastle.operator.bc.BcDigestCalculatorProvider;
import org.bouncycastle.operator.jcajce.JcaContentSignerBuilder;

/** Utilidades para la creaci&oacute;n de certificados X&#46;509. */
public final class CertUtil {

	private static final String KEY_PAIR_ALGORITHM = "EC"; //$NON-NLS-1$

	private static final String EC_CURVE = "secp384r1"; //$NON-NLS-1$

	private static final String PROVIDER = "BC"; //$NON-NLS-1$

	private static final String DEFAULT_LOCALHOST_IP = "127.0.0.1"; //$NON-NLS-1$

	private static final String DEFAULT_LOCALHOST_HOSTNAME = "localhost"; //$NON-NLS-1$

	private static final String SIGNATURE_ALGORITHM = "SHA384withECDSA"; //$NON-NLS-1$

	public static final String ROOT_CERTIFICATE_PRINCIPAL = "CN=Autofirma ROOT"; //$NON-NLS-1$

	/** Contiene la CA y el certificado SSL generado para un <i>host</i>. */
	public static final class CertPack {

		private final Certificate sslCert;
		private final PrivateKey prK;
		private final String alias;
		private final char[] password;
		private byte[] p12 = null;
		private final Certificate caCert;

		private CertPack(final Certificate caCertificate,
				         final PrivateKeyEntry sslCertificatePrivateKeyEntry,
				         final String sslCertificateAlias,
				         final char[] storePassword) {

			this.sslCert = sslCertificatePrivateKeyEntry.getCertificate();
			this.caCert = caCertificate;
			this.prK = sslCertificatePrivateKeyEntry.getPrivateKey();
			this.alias = sslCertificateAlias;
			this.password = storePassword != null ? storePassword.clone() : null;
		}

		public Certificate getSslCertificate() {
			return this.sslCert;
		}

		public Certificate getCaCertificate() {
			return this.caCert;
		}

		public byte[] getPkcs12() throws KeyStoreException, NoSuchAlgorithmException, CertificateException, IOException {
			if (this.p12 == null) {
				final KeyStore keyStore = KeyStore.getInstance("PKCS12"); //$NON-NLS-1$
				keyStore.load(null, null);
				keyStore.setKeyEntry(
					this.alias,
					this.prK,
					this.password,
					new Certificate[] { this.sslCert, this.caCert }
				);
                try (ByteArrayOutputStream baos = new ByteArrayOutputStream()) {
                    keyStore.store(baos, this.password);
                    this.p12 = baos.toByteArray();
                }
            }
			return this.p12 != null ? this.p12.clone() : null;
		}
	}

	private CertUtil() {
		// No instanciable.
	}

	/** Genera una tupla con un certificado de CA y un certificado SSL emitido por &eacute;l
	 * para la comunicaci&oacute;n con el equipo local.
	 * @param sslCertificateAlias Alias con el que identificar el certificado SSL
	 * @param storePassword Contrase&ntilde;a del almac&eacute;n de claves a generar.
	 * @return Tupla con un certificado de CA y un certificado SSL
	 * @throws NoSuchAlgorithmException Si no se soporta un algoritmo necesario.
	 * @throws CertificateException Si no se puede generar el certificado.
	 * @throws IOException El cualquier otro tipo de problema. */
	public static CertPack getCertPackForLocalhostSsl(final String sslCertificateAlias,
			                                          final String storePassword) throws NoSuchAlgorithmException,
	                                                                                     CertificateException,
	                                                                                     IOException {
		return getCertPackForHostSsl(
			sslCertificateAlias,
			storePassword,
			DEFAULT_LOCALHOST_IP,
			DEFAULT_LOCALHOST_IP,
			new String[] { DEFAULT_LOCALHOST_IP, DEFAULT_LOCALHOST_HOSTNAME },
			ROOT_CERTIFICATE_PRINCIPAL
		);
	}

	/** Genera una tupla con un certificado de CA y un certificado SSL emitido por &eacute;l
	 * para la comunicaci&oacute;n.
	 * @param sslCertificateAlias Alias con el que identificar el certificado SSL.
	 * @param storePassword Contrase&ntilde;a del almac&eacute;n de claves a generar.
	 * @param commonName Nombre com&uacute;n que se usar&aacute; en el certificado.
	 * @param ipAddress Direcci&oacute;n IP del <i>host</i>.
	 * @param hostNames Listado de nombres de dominio SSL.
	 * @param rootName Principal X&#46;500 de la CA a crear (por ejemplo <i>CN=Nombre</i>).
	 * @return Tupla con un certificado de CA y un certificado SSL.
	 * @throws NoSuchAlgorithmException Si no se soporta un algoritmo necesario.
	 * @throws CertificateException Si no se puede generar el certificado.
	 * @throws IOException El cualquier otro tipo de problema. */
	public static CertPack getCertPackForHostSsl(final String sslCertificateAlias,
			                                     final String storePassword,
			                                     final String commonName,
			                                     final String ipAddress,
			                                     final String[] hostNames,
			                                     final String rootName) throws NoSuchAlgorithmException,
	                                                                           CertificateException,
	                                                                           IOException {
		Security.addProvider(new BouncyCastleProvider());
		final PrivateKeyEntry caCertificatePrivateKeyEntry = generateCaCertificate(
			rootName
		);

		final String cn = commonName != null
				? commonName
				: hostNames != null && hostNames.length > 0 && hostNames[0] != null
					? hostNames[0]
					: ipAddress;

		final PrivateKeyEntry sslCertificatePrivateKeyEntry = generateSslCertificate(
			cn,
			ipAddress,
			hostNames,
			caCertificatePrivateKeyEntry
		);
		return new CertPack(
			caCertificatePrivateKeyEntry.getCertificate(),
			sslCertificatePrivateKeyEntry,
			sslCertificateAlias,
			storePassword.toCharArray()
		);
	}

	/** Genera un certificado de CA apto para la emisi&oacute;n de un certificado SSL.
	 * @param subjectPrincipal Principal del titular del certificado.
	 * @return Entrada con el certificado y su conjunto de claves.
	 * @throws NoSuchAlgorithmException Cuando no se reconoce el algoritmo de generaci&oacute;n de claves.
	 * @throws CertificateException Cuando ocurre un error en la codificaci&oacute;n del certificado.
	 * @throws IOException Cuando ocurre un error al generar el certificado. */
	private static PrivateKeyEntry generateCaCertificate(final String subjectPrincipal) throws NoSuchAlgorithmException,
	                                                                                           CertificateException,
	                                                                                           IOException {
		final KeyPair keyPair = generateKeyPair();

		final Date expirationDate = new Date();
		expirationDate.setTime(new Date().getTime()+(long)10*365*24*3600*1000);
		final X509v3CertificateBuilder generator = new JcaX509v3CertificateBuilder(
			new X500Name(subjectPrincipal),
			BigInteger.valueOf(new SecureRandom().nextInt()),
			new Date(),
			expirationDate,
			new X500Name(subjectPrincipal),
			keyPair.getPublic()
		);

		final DigestCalculator digCalc;
		try {
			digCalc = new BcDigestCalculatorProvider().get(
				new AlgorithmIdentifier(OIWObjectIdentifiers.idSHA1)
			);
		}
		catch (final OperatorCreationException e) {
			throw new IOException("No se ha podido inicializar el operador de cifrado: " + e, e); //$NON-NLS-1$
		}
		final X509ExtensionUtils x509ExtensionUtils = new X509ExtensionUtils(digCalc);

		final byte[] encoded = keyPair.getPublic().getEncoded();
		final SubjectPublicKeyInfo subjectPublicKeyInfo = SubjectPublicKeyInfo.getInstance(
			ASN1Sequence.getInstance(encoded)
		);
		generator.addExtension(
			Extension.subjectKeyIdentifier,
			false,
			x509ExtensionUtils.createSubjectKeyIdentifier(subjectPublicKeyInfo)
		);
		generator.addExtension(
			Extension.basicConstraints,
			true,
			new BasicConstraints(0)
		);

		final KeyUsage usage = new KeyUsage(
			KeyUsage.keyCertSign |
			KeyUsage.cRLSign
		);
		generator.addExtension(Extension.keyUsage, true, usage);

		final X509Certificate cert;
		try {
			cert = new JcaX509CertificateConverter().setProvider(PROVIDER).getCertificate(
				generator.build(
					new JcaContentSignerBuilder(SIGNATURE_ALGORITHM).setProvider(PROVIDER).build(
						keyPair.getPrivate()
					)
				)
			);
		}
		catch (final OperatorCreationException e) {
			throw new CertificateException("Error durante la construccion del certificado CA: " + e, e); //$NON-NLS-1$
		}

		return new PrivateKeyEntry(
			keyPair.getPrivate(),
			new Certificate[] {
				cert
			}
		);
	}

	private static PrivateKeyEntry generateSslCertificate(final String commonName,
			                                              final String ipAddress,
			                                              final String[] hostNames,
			                                              final PrivateKeyEntry issuerKeyEntry) throws NoSuchAlgorithmException,
			                                                                                           CertificateException {
		final KeyPair pair = generateKeyPair();
		final X509Certificate cert;
		try {
			final Date expirationDate = new Date();
			expirationDate.setTime(new Date().getTime()+(long)10*365*24*3600*1000);
			final X500Name issuerDN = new JcaX509CertificateHolder(
				(X509Certificate) issuerKeyEntry.getCertificate()
			).getSubject();

			final X509v3CertificateBuilder certBuilder = new JcaX509v3CertificateBuilder(
				issuerDN,
				BigInteger.valueOf(new SecureRandom().nextInt()),
				new Date(),
				expirationDate,
				new X500Name("CN=" + commonName), //$NON-NLS-1$
				pair.getPublic()
			);

			final JcaX509ExtensionUtils extUtils = new JcaX509ExtensionUtils();
			certBuilder.addExtension(
				Extension.subjectKeyIdentifier,
				false,
				extUtils.createSubjectKeyIdentifier(pair.getPublic())
			);
			certBuilder.addExtension(
				Extension.basicConstraints,
				false,
				new BasicConstraints(false)
			);
			certBuilder.addExtension(
				Extension.keyUsage,
				true,
				new KeyUsage(KeyUsage.digitalSignature)
			);
			certBuilder.addExtension(
				Extension.extendedKeyUsage,
				false,
				new ExtendedKeyUsage(KeyPurposeId.id_kp_serverAuth)
			);
			certBuilder.addExtension(
				Extension.authorityKeyIdentifier,
				false,
				extUtils.createAuthorityKeyIdentifier(
					issuerKeyEntry.getCertificate().getPublicKey()
				)
			);

			final List<GeneralName> altNames = new ArrayList<>();
			altNames.add(new GeneralName(GeneralName.iPAddress, ipAddress));
			if (hostNames != null) {
				for (final String hostName : hostNames) {
					if (hostName != null) {
						altNames.add(new GeneralName(GeneralName.dNSName, hostName));
					}
				}
			}
			final GeneralNames subjectAltName = new GeneralNames(
				altNames.toArray(new GeneralName[0])
			);
			certBuilder.addExtension(Extension.subjectAlternativeName, false, subjectAltName);

			final ContentSigner caSigner = new JcaContentSignerBuilder(
				SIGNATURE_ALGORITHM
			).setProvider(PROVIDER).build(
				issuerKeyEntry.getPrivateKey()
			);
			cert = new JcaX509CertificateConverter().setProvider(PROVIDER)
				.getCertificate(certBuilder.build(caSigner));
		}
		catch (final Exception | Error e) {
			throw new CertificateException("Error al generar el certificado SSL", e); //$NON-NLS-1$
		}
		return new PrivateKeyEntry(
			pair.getPrivate(),
			new Certificate[] {
				cert
			}
		);
	}

	private static KeyPair generateKeyPair() throws NoSuchAlgorithmException, CertificateException {
		final KeyPairGenerator keyPairGenerator;
		try {
			keyPairGenerator = KeyPairGenerator.getInstance(KEY_PAIR_ALGORITHM, PROVIDER);
		}
		catch (final NoSuchProviderException e) {
			throw new CertificateException("No se ha encontrado el proveedor criptografico " + PROVIDER + ": " + e, e); //$NON-NLS-1$ //$NON-NLS-2$
		}
		try {
			keyPairGenerator.initialize(new ECGenParameterSpec(EC_CURVE), new SecureRandom());
		}
		catch (final InvalidAlgorithmParameterException e) {
			throw new CertificateException("No se ha podido inicializar la curva EC " + EC_CURVE + ": " + e, e); //$NON-NLS-1$ //$NON-NLS-2$
		}
		return keyPairGenerator.generateKeyPair();
	}
}