package es.gob.afirma.ciphers;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.security.GeneralSecurityException;
import java.security.InvalidAlgorithmParameterException;
import java.security.InvalidKeyException;
import java.security.NoSuchAlgorithmException;
import java.security.SecureRandom;

import javax.crypto.BadPaddingException;
import javax.crypto.Cipher;
import javax.crypto.IllegalBlockSizeException;
import javax.crypto.NoSuchPaddingException;
import javax.crypto.spec.GCMParameterSpec;
import javax.crypto.spec.SecretKeySpec;

import org.json.JSONException;
import org.json.JSONObject;

import es.gob.afirma.core.misc.Base64;

/**
 * Cifra y descifra datos con el algoritmo AES.
 */
public class AesServerCipher implements ServerCipher {

	private static final String ALGORITHM_AES_GCM = "AES-GCM"; //$NON-NLS-1$
	private static final String TRANSFORMATION_AES_GCM = "AES/GCM/NoPadding"; //$NON-NLS-1$
	private static final int GCM_IV_LENGTH = 12;
	private static final int GCM_TAG_LENGTH = 128;
	private static final SecureRandom SECURE_RANDOM = new SecureRandom();

	private final byte[] key;

	private final ServerCipher legacyDecipher;

	public AesServerCipher(final String cipherConfig) throws JSONException, IOException {

		final JSONObject json = new JSONObject(cipherConfig);

		final String cipherKey = json.getString("key"); //$NON-NLS-1$

		this.key = cipherKey != null ? Base64.decode(cipherKey) : null;
		if (!ALGORITHM_AES_GCM.equals(json.getString("algo"))) { //$NON-NLS-1$
			throw new JSONException("No se admite el algoritmo AES indicado."); //$NON-NLS-1$
		}

		final String legacyDesKey = json.getString("legacydes"); //$NON-NLS-1$
		this.legacyDecipher = legacyDesKey != null
			? new DesServerCipher(legacyDesKey.getBytes())
			: null;
	}

	public AesServerCipher(final byte[] key) {
		this.key = key;
		this.legacyDecipher = null;
	}

	@Override
	public byte[] decipherData(final byte[] data) throws InvalidKeyException, NoSuchAlgorithmException,
															NoSuchPaddingException, InvalidAlgorithmParameterException,
															IllegalBlockSizeException, BadPaddingException,
															GeneralSecurityException, IOException {

		final String originalB64Data = new String(data, StandardCharsets.UTF_8).replace("_", "/").replace("-", "+");   //$NON-NLS-1$//$NON-NLS-2$ //$NON-NLS-3$ //$NON-NLS-4$

		return decipherData(originalB64Data);
	}


	@Override
	public byte[] decipherData(final String dataB64) throws InvalidKeyException, NoSuchAlgorithmException,
														NoSuchPaddingException, InvalidAlgorithmParameterException,
														IllegalBlockSizeException, BadPaddingException,
														GeneralSecurityException, IOException {

		byte[] decipheredData;
		try {
			final byte[] cipheredData = Base64.decode(dataB64);
			if (cipheredData.length < GCM_IV_LENGTH + GCM_TAG_LENGTH / 8) {
				throw new IOException("Los datos cifrados AES-GCM estan incompletos."); //$NON-NLS-1$
			}
			final byte[] cipherIv = new byte[GCM_IV_LENGTH];
			System.arraycopy(cipheredData, 0, cipherIv, 0, GCM_IV_LENGTH);
			final byte[] encryptedData = new byte[cipheredData.length - GCM_IV_LENGTH];
			System.arraycopy(cipheredData, GCM_IV_LENGTH, encryptedData, 0, encryptedData.length);

			final Cipher cipher = Cipher.getInstance(TRANSFORMATION_AES_GCM);
			initCipher(cipher, Cipher.DECRYPT_MODE, cipherIv);
			decipheredData = cipher.doFinal(encryptedData);
		}
		catch (final Exception e) {
			// Si se definio un metodo alternativo de descifrado, se utilizara, aunque en caso de error, se devolvera
			// el error del metodo principal
			if (this.legacyDecipher != null) {
				try {
					return this.legacyDecipher.decipherData(dataB64);
				}
				catch (final Exception e2) {
					// Ignoramos este error en favor del error principal
				}
			}
			throw e;
		}

		return decipheredData;
	}

	@Override
	public String cipherData(final byte[] data) throws NoSuchAlgorithmException, NoSuchPaddingException,
														InvalidKeyException, InvalidAlgorithmParameterException,
														IllegalBlockSizeException, BadPaddingException {

		final byte[] cipherIv = new byte[GCM_IV_LENGTH];
		SECURE_RANDOM.nextBytes(cipherIv);

		final Cipher cipher = Cipher.getInstance(TRANSFORMATION_AES_GCM);
		initCipher(cipher, Cipher.ENCRYPT_MODE, cipherIv);
		final byte[] encryptedData = cipher.doFinal(data);
		final byte[] cipheredData = new byte[cipherIv.length + encryptedData.length];
		System.arraycopy(cipherIv, 0, cipheredData, 0, cipherIv.length);
		System.arraycopy(encryptedData, 0, cipheredData, cipherIv.length, encryptedData.length);

		return Base64.encode(cipheredData, true);
	}

	private void initCipher(final Cipher cipher, final int mode, final byte[] cipherIv)
			throws InvalidKeyException, InvalidAlgorithmParameterException {
		final SecretKeySpec secretKey = new SecretKeySpec(this.key, "AES"); //$NON-NLS-1$
		cipher.init(mode, secretKey, new GCMParameterSpec(GCM_TAG_LENGTH, cipherIv));
	}
}