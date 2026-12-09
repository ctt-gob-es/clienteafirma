package es.gob.afirma.core.misc;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

import org.junit.Assert;
import org.junit.Test;

/** Pruebas de detecci&oacute;n de documentos Microsoft Office 97-2003.
 * @author Tom&aacute;s Garc&iacute;a-Mer&aacute;s */
public final class TestOfficeMIMEDetection {

	/** Prueba la detecci&oacute;n de documentos Excel.
	 * @throws Exception En cualquier error. */
	@SuppressWarnings("static-method")
	@Test
	public void testExcelDetection() throws Exception {
		final byte[] file;
		try (
			final InputStream is = ClassLoader.getSystemResourceAsStream("excel.xls") //$NON-NLS-1$
		) {
			file = AOUtil.getDataFromInputStream(is);
		}
		final String mime = new MimeHelper(file).getMimeType();
		Assert.assertEquals("El MIME-Type obtenido no es correcto para el fichero Excel: " + mime, "application/vnd.ms-excel", mime); //$NON-NLS-1$ //$NON-NLS-2$
	}

	/** Prueba la detecci&oacute;n de documentos Word.
	 * @throws Exception En cualquier error. */
	@SuppressWarnings("static-method")
	@Test
	public void testWordDetection() throws Exception {
		final byte[] file;
		try (
			final InputStream is = ClassLoader.getSystemResourceAsStream("word.doc") //$NON-NLS-1$
		) {
			file = AOUtil.getDataFromInputStream(is);
		}
		final String mime = new MimeHelper(file).getMimeType();
		Assert.assertEquals("El MIME-Type obtenido no es correcto para el fichero Word: " + mime, "application/msword", mime); //$NON-NLS-1$ //$NON-NLS-2$
	}

	/** Prueba la detecci&oacute;n de documentos Word tipo OOXML.
	 * @throws Exception En cualquier error. */
	@SuppressWarnings("static-method")
	@Test
	public void testWordOoxmlDetection() throws Exception {
		final byte[] file;
		try (
			final InputStream is = ClassLoader.getSystemResourceAsStream("Nuevo_Documento_de_Microsoft_Word.docx") //$NON-NLS-1$
		) {
			file = AOUtil.getDataFromInputStream(is);
		}
		final String mime = new MimeHelper(file).getMimeType();
		Assert.assertEquals("El MIME-Type obtenido no es correcto para el fichero Word: " + mime, "application/vnd.openxmlformats-officedocument.wordprocessingml.document", mime); //$NON-NLS-1$ //$NON-NLS-2$
		Assert.assertTrue("El documento Word OOXML no se ha reconocido como tal", OfficeAnalizer.isOOXMLDocument(file)); //$NON-NLS-1$
	}

	/** Comprueba el rechazo de entradas que no son documentos OOXML. */
	@SuppressWarnings("static-method")
	@Test
	public void testInvalidOoxmlDocumentStructure() {
		Assert.assertFalse(OfficeAnalizer.isOOXMLDocument(null));
		Assert.assertFalse(OfficeAnalizer.isOOXMLDocument(new byte[0]));
		Assert.assertFalse(OfficeAnalizer.isOOXMLDocument(new byte[] { 1, 2, 3 }));
	}

	/** Comprueba la compatibilidad con nombres de entrada que usan barras invertidas. */
	@SuppressWarnings("static-method")
	@Test
	public void testOoxmlDocumentWithBackslashEntryPaths() throws IOException {
		final ByteArrayOutputStream zipData = new ByteArrayOutputStream();
		try (final ZipOutputStream zip = new ZipOutputStream(zipData)) {
			zip.putNextEntry(new ZipEntry("[Content_Types].xml")); //$NON-NLS-1$
			zip.closeEntry();
			zip.putNextEntry(new ZipEntry("_rels\\.rels")); //$NON-NLS-1$
			zip.closeEntry();
			zip.putNextEntry(new ZipEntry("docProps\\app.xml")); //$NON-NLS-1$
			zip.closeEntry();
			zip.putNextEntry(new ZipEntry("docProps\\core.xml")); //$NON-NLS-1$
			zip.closeEntry();
		}
		Assert.assertTrue(OfficeAnalizer.isOOXMLDocument(zipData.toByteArray()));
	}

	/** Prueba la detecci&oacute;n de documentos PowerPoint.
	 * @throws Exception En cualquier error. */
	@SuppressWarnings("static-method")
	@Test
	public void testPowerPointDetection() throws Exception {
		final byte[] file;
		try (
			final InputStream is = ClassLoader.getSystemResourceAsStream("powerpoint.ppt") //$NON-NLS-1$
		) {
			file = AOUtil.getDataFromInputStream(is);
		}
		final String mime = new MimeHelper(file).getMimeType();
		Assert.assertEquals("El MIME-Type obtenido no es correcto para el fichero PowerPoint: " + mime, "application/vnd.ms-powerpoint", mime); //$NON-NLS-1$ //$NON-NLS-2$
	}

	/** Prueba la detecci&oacute;n de documentos Project.
	 * @throws Exception En cualquier error. */
	@SuppressWarnings("static-method")
	@Test
	public void testProjectDetection() throws Exception {
		final byte[] file;
		try (
			final InputStream is = ClassLoader.getSystemResourceAsStream("project.mpp") //$NON-NLS-1$
		) {
			file = AOUtil.getDataFromInputStream(is);
		}
		final String mime = new MimeHelper(file).getMimeType();
		Assert.assertEquals("El MIME-Type obtenido no es correcto para el fichero Project: " + mime, "application/vnd.ms-project", mime); //$NON-NLS-1$ //$NON-NLS-2$
	}

	/** Prueba la detecci&oacute;n de documentos Visio.
	 * @throws Exception En cualquier error. */
	@SuppressWarnings("static-method")
	@Test
	public void testVisioDetection() throws Exception {
		final byte[] file;
		try (
			final InputStream is = ClassLoader.getSystemResourceAsStream("visio.vsd") //$NON-NLS-1$
		) {
			file = AOUtil.getDataFromInputStream(is);
		}
		final String mime = new MimeHelper(file).getMimeType();
		Assert.assertEquals("El MIME-Type obtenido no es correcto para el fichero Visio: " + mime, "application/vnd.visio", mime); //$NON-NLS-1$ //$NON-NLS-2$
	}

}
