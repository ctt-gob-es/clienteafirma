package es.gob.afirma.core.misc;

import java.io.File;
import java.util.logging.Level;
import java.util.logging.Logger;

import javax.xml.parsers.DocumentBuilder;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import javax.xml.parsers.SAXParser;
import javax.xml.parsers.SAXParserFactory;

import org.w3c.dom.Document;
import org.xml.sax.EntityResolver;
import org.xml.sax.InputSource;
import org.xml.sax.SAXException;
import org.xml.sax.SAXNotRecognizedException;
import org.xml.sax.SAXNotSupportedException;

/**
 * Constructor de objetos para la carga de docuemntos XML.
 */
public class SecureXmlBuilder {

	private static DocumentBuilderFactory SECURE_BUILDER_FACTORY = null;

    private static SAXParserFactory SAX_FACTORY = null;

	private static final Logger LOGGER = Logger.getLogger("es.gob.afirma"); //$NON-NLS-1$

	private static String docBuilderClassName = null;
	private static ClassLoader classLoader = null;

	/**
	 * Obtiene un generador de &aacute;boles DOM con el que crear o cargar un XML.
	 * @return Generador de &aacute;rboles DOM.
	 * @throws ParserConfigurationException Cuando ocurre un error durante la creaci&oacute;n.
	 */
	public static DocumentBuilder getSecureDocumentBuilder() throws ParserConfigurationException {
		if (SECURE_BUILDER_FACTORY == null) {
			SECURE_BUILDER_FACTORY = createSecureDocumentBuilderFactory();
		}

		// Existe la posibilidad de establecer un EntityResolver que devuelva un InputSource vacio para cualquier
		// entidad externa, pero esto permitiría cargar XML que no queremos cargar por considerarlo inseguro,
		// por lo que no vamos a hacerlo y dejaremos que falle la carga de aquellos XML que consideramos inseguros.

		return SECURE_BUILDER_FACTORY.newDocumentBuilder();
	}

	private static DocumentBuilderFactory createSecureDocumentBuilderFactory() throws ParserConfigurationException {
		DocumentBuilderFactory dbf;
		if (docBuilderClassName != null) {
			try {
				dbf = DocumentBuilderFactory.newInstance(
						"org.apache.xerces.jaxp.DocumentBuilderFactoryImpl",
						classLoader != null ? classLoader : SecureXmlBuilder.class.getClassLoader()
				);
			}
			catch (final Exception e) {
				LOGGER.log(Level.WARNING, "No se ha podido cargar la implementacion de DocumentBuilderFactory '" + docBuilderClassName + "', se usara la implementacion por defecto", e); //$NON-NLS-1$ //$NON-NLS-2$
				dbf = DocumentBuilderFactory.newInstance();
			}
		}
		else {
			dbf = DocumentBuilderFactory.newInstance();
		}

		try {
			dbf.setFeature(SecureXmlConstants.FEATURE_SECURE_PROCESSING, true);
		}
		catch (final ParserConfigurationException e) {
			LOGGER.log(Level.WARNING, "El proveedor no es compatible con la caracteristica FEATURE_SECURE_PROCESSING. Se usaran el resto de opciones de seguridad", e); //$NON-NLS-1$
		}
		dbf.setFeature(SecureXmlConstants.FEATURE_DISALLOW_DOCTYPE_DECL, true);
		dbf.setFeature(SecureXmlConstants.FEATURE_EXTERNAL_GENERAL_ENTITIES, false);
		dbf.setFeature(SecureXmlConstants.FEATURE_EXTERNAL_PARAMETER_ENTITIES, false);
		dbf.setFeature(SecureXmlConstants.FEATURE_LOAD_EXTERNAL_DTD, false);

		// Los siguientes atributos deberia establececerlos automaticamente la implementacion de
		// la biblioteca al habilitar la caracteristica anterior. Por si acaso, los establecemos
		// expresamente
		final String[] securityProperties = new String[] {
				SecureXmlConstants.ATTRIBUTE_ACCESS_EXTERNAL_DTD,
				SecureXmlConstants.ATTRIBUTE_ACCESS_EXTERNAL_SCHEMA,
				SecureXmlConstants.ATTRIBUTE_ACCESS_EXTERNAL_STYLESHEET
		};
		for (final String securityProperty : securityProperties) {
			try {
				dbf.setAttribute(securityProperty, ""); //$NON-NLS-1$
			}
			catch (final Exception e) {
				// Podemos las trazas en debug, ya que estas propiedades son adicionales
				// a la activacion del procesado seguro y algunas de ellas no estan soportadas por todas
				// las implementaciones de la API
				LOGGER.log(Level.FINE, "No se ha podido establecer una propiedad de seguridad '" + securityProperty + "' en la factoria XML"); //$NON-NLS-1$ //$NON-NLS-2$ //$NON-NLS-3$
			}
		}

		dbf.setValidating(false);
		dbf.setNamespaceAware(true);
		dbf.setXIncludeAware(false);
		dbf.setExpandEntityReferences(false);
		return dbf;
	}

	/**
     * Construye un parser SAX seguro que no accede a recursos externos.
     * @return Factor&iacute;a segura.
	 * @throws SAXException Cuando ocurre un error de SAX.
	 * @throws ParserConfigurationException Cuando no se puede crear el parser.
     */
	public static SAXParser getSecureSAXParser() throws ParserConfigurationException, SAXException {
		if (SAX_FACTORY == null) {
			SAX_FACTORY = createSecureSAXParserFactory();
		}
		final SAXParser parser = SAX_FACTORY.newSAXParser();
		final String[] securityProperties = new String[] {
				SecureXmlConstants.ATTRIBUTE_ACCESS_EXTERNAL_DTD,
				SecureXmlConstants.ATTRIBUTE_ACCESS_EXTERNAL_SCHEMA,
				SecureXmlConstants.ATTRIBUTE_ACCESS_EXTERNAL_STYLESHEET
		};
		for (final String securityProperty : securityProperties) {
			setPropertyIfSupported(parser, securityProperty, ""); //$NON-NLS-1$
		}

		// El resolvedor actua como salvaguarda adicional en implementaciones que no
		// soporten alguna de las caracteristicas SAX configuradas en la factoria.
		parser.getXMLReader().setEntityResolver(new EntityResolver() {
			@Override
			public InputSource resolveEntity(final String publicId, final String systemId) {
				return new InputSource(new java.io.StringReader("")); //$NON-NLS-1$
			}
		});
		return parser;
	}

	private static SAXParserFactory createSecureSAXParserFactory() throws SAXNotSupportedException,
			SAXNotRecognizedException, ParserConfigurationException {
		final SAXParserFactory spf = SAXParserFactory.newInstance();

		// Desactivamos las caracteristicas que permiten la carga de elementos externos.
		// No todas las implementaciones JAXP reconocen todas las caracteristicas SAX.
		try {
			spf.setFeature(SecureXmlConstants.FEATURE_SECURE_PROCESSING, true);
		}
		catch (final ParserConfigurationException e) {
			LOGGER.log(Level.WARNING, "El proveedor no es compatible con la caracteristica FEATURE_SECURE_PROCESSING. Se usaran el resto de opciones de seguridad", e); //$NON-NLS-1$
		}
		spf.setFeature(SecureXmlConstants.FEATURE_DISALLOW_DOCTYPE_DECL, true);
		spf.setFeature(SecureXmlConstants.FEATURE_EXTERNAL_GENERAL_ENTITIES, false); //$NON-NLS-1$
		spf.setFeature(SecureXmlConstants.FEATURE_EXTERNAL_PARAMETER_ENTITIES, false); //$NON-NLS-1$
		spf.setFeature(SecureXmlConstants.FEATURE_LOAD_EXTERNAL_DTD, false); //$NON-NLS-1$

		spf.setValidating(false);
		spf.setNamespaceAware(true);

		return spf;
	}

	private static void setPropertyIfSupported(final SAXParser parser, final String property, final String value) {
		try {
			parser.setProperty(property, value);
		}
		catch (final SAXNotRecognizedException e) {
			LOGGER.log(Level.FINE, "El parser SAX no reconoce la propiedad '" + property + "'"); //$NON-NLS-1$ //$NON-NLS-2$
		}
		catch (final SAXNotSupportedException e) {
			LOGGER.log(Level.FINE, "El parser SAX no soporta la propiedad '" + property + "'"); //$NON-NLS-1$ //$NON-NLS-2$
		}
	}

	/**
	 * Establece la implementaci&oacute;n de DocumentBuilderFactory que se usar&aacute; para crear los
	 * generadores de &aacute;rboles DOM.
	 * @param docBuilderClassName Nombre de la clase de la implementaci&oacute;n.
	 * @param classLoader Cargador de clases a usar para cargar la implementaci&oacute;n. Si es {@code null}
	 * se usar&aacute; el cargador de clases por defecto.
	 * @throws ParserConfigurationException Cuando ocurre un error durante la creaci&oacute;n.
	 */
	public static void setDocumentBuilderFactoryImplementation(String docBuilderClassName, ClassLoader classLoader) throws ParserConfigurationException {
		SecureXmlBuilder.docBuilderClassName = docBuilderClassName;
		SecureXmlBuilder.classLoader = classLoader;

		if (SECURE_BUILDER_FACTORY != null) {
			SECURE_BUILDER_FACTORY = createSecureDocumentBuilderFactory();
		}
	}

	public static void main(String[] args) throws Exception {

		File xmlFile = new File("C:\\Users\\carlos.gamuci\\OneDrive - Ricoh Europe PLC\\Desktop\\descifrado.xml");

		DocumentBuilder builder = SecureXmlBuilder.getSecureDocumentBuilder();
		Document xml =	builder.parse(xmlFile);
		System.out.println("FIN");
	}
}