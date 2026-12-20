package es.gob.afirma.signers.pades;

import java.lang.reflect.Method;
import java.util.Properties;

import org.junit.Test;

import es.gob.afirma.signers.tsp.pkcs7.CMSTimestamper;
import es.gob.afirma.signers.tsp.pkcs7.TsaParams;

import static org.junit.Assert.assertTrue;

/** Regression test for building a CMS timestamper from TsaParams. */
public final class TestPdfTimestamperTsa {

	private static final String TSA_URL = "http://example.com/tsa";

	@SuppressWarnings("static-method")
	@Test
	public void testBuildCmsTimeStamperWithTsaParams() throws Exception {
		final Properties extraParams = new Properties();
		extraParams.setProperty("tsaURL", TSA_URL);
		final TsaParams tsaParams = new TsaParams(extraParams);

		final Method initialize = PdfTimestamper.class.getDeclaredMethod("initialize");
		initialize.setAccessible(true);
		initialize.invoke(null);

		final Method build = PdfTimestamper.class.getDeclaredMethod("buildCmsTimeStamper", Object.class);
		build.setAccessible(true);
		final Object timestamper = build.invoke(null, tsaParams);

		assertTrue(timestamper instanceof CMSTimestamper);
	}
}
