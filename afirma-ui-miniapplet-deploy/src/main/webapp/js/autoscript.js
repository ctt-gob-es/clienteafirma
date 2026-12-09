
if (document.all && !window.setTimeout.isPolyfill) {
	var __nativeST__ = window.setTimeout;
	window.setTimeout = function (vCallback, nDelay /*, argumentToPass1, argumentToPass2, etc. */) {
		var aArgs = Array.prototype.slice.call(arguments, 2);
		return __nativeST__(vCallback instanceof Function ? function () {
			vCallback.apply(null, aArgs);
		} : vCallback, nDelay);
	};
	window.setTimeout.isPolyfill = true;
}

// En IE esta variable viene como indefinida, por lo que se da esta solucion para mantener la 
// compatibilidad
if (!window.location.origin) {
	window.location.origin = window.location.protocol + "//" + window.location.hostname
	+ (window.location.port ? ':' + window.location.port : '');
}

var originalXMLHttpRequest = window.XMLHttpRequest;

var SupportDialog;

var AutoScript = ( function ( window, undefined ) {

		var VERSION = "1.10.1";
		var VERSION_CODE = 4;

		/* ========== DEPRECADO: No se utiliza, pero se mantiene por compatibilidad con los despliegues del MiniApplet. */
		var JAVA_ARGUMENTS = null;
		var SYSTEM_PROPERTIES = null;
		/* ========== */
		
		var clienteFirma = null;

		var storageServletAddress = null;

		var retrieverServletAddress = null;

		var severeTimeDelay = false;
		
		var stickySignatory = false;
		
		var resetStickySignatory = false;
		
		var appName = null;
		
		var serviceTimeout = null;
		
		var showDialog = true;
				
		var DOMAIN_NAME;
		try {
			DOMAIN_NAME = window.location.hostname; 
		}
		catch (e) {
			DOMAIN_NAME = null;
		}

		var LOCALIZED_STRINGS = new Array();
	  	LOCALIZED_STRINGS["es_ES"] = {
		    access_from_pc: "Acceda desde un PC para realizar el tr&aacute;mite.",
		    android_download_url: "<a href='https://play.google.com/store/apps/details?id=es.gob.afirma'><img alt='Desc&aacute;rgalo de Google Play' src='https://play.google.com/intl/en_us/badges/images/generic/es-play-badge-border.png'/></a>",
		    checktime_warn: "Se ha detectado un desfase horario entre su sistema y el servidor. Se recomienda que se corrija antes de pulsar Aceptar para continuar.",
		    checktime_err: "Se ha detectado un desfase horario entre su sistema y el servidor. Debe corregir la hora de su sistema y recargar esta p&aacute;gina antes de continuar.",
		    checktime_local_time: "Hora de su sistema",
		    checktime_server_time: "Hora del servidor",
		    close: "Cerrar",
		    contact_admin: "Por favor, informe del error si el problema persiste: ",
		    error_connecting_autofirma: "No es posible conectar con Autofirma debido a un problema de comunicaci&oacute;n o de instalaci&oacute;n del cliente. En caso de no tenerlo instalado, puede descargarse desde el siguiente enlace:",
		    error_connecting_client: "No es posible conectar con el cliente de firma debido a un problema de comunicaci&oacute;n o de instalaci&oacute;n del cliente. En caso de no tenerlo instalado, puede descargarse desde el siguiente enlace:",
		    error_connecting_service: "No se ha podido conectar con el servicio de la aplicaci&oacute;n de firma. Es probable que no pueda completar firmas electr&oacute;nicas desde esta p&aacute;gina.",
		    error_connecting_server_recovering: "No se pudo conectar con el servicio de la aplicaci&oacute;n para recuperar el resultado de la operaci&oacute;n.",
		    firefox_reinstall_message: "Instalar o restaurar Autofirma requerir&aacute; cerrar el navegador y reiniciar el tr&aacute;mite.",
		    install_client: "<br>Si lo tiene instalado o lo acaba de instalar, pulse el bot&oacute;n para reintentar la operaci&oacute;n.",
		    ios_download_url: "<a href='https://apps.apple.com/us/app/cliente-firma-movil/id627410001?itsct=apps_box_badge&amp;itscg=30200'><img src='https://tools.applemediaservices.com/api/badges/download-on-the-app-store/black/es-es?size=250x83&amp;releaseDate=1381536000' alt='Descarga en la App Store'></a>",
		    loading: "Cargando",
		    no_compatible_procedure: "Esta aplicaci&oacute;n no permite firmar desde el navegador en dispositivos m&oacute;viles.",
				pc_download_url: "<a target='_blank' href='https://firmaelectronica.gob.es/ciudadanos/descargas'>Portal de Firma Electr&oacute;nica</a>",
		    procedure_from_url: "Puede realizar el tr&aacute;mite desde la siguiente aplicaci&oacute;n:",
		    restore_installation: "Si lo tiene instalado, puede restaurar la instalaci&oacute;n desde Autofirma en Herramientas -> Restaurar instalaci&oacute;n",
		    retry_operation: "Reintentar operaci\u00F3n",
		    timeout_receiving_sign: "No se ha podido conectar con el cliente de firma. Si no lo tiene instalado, puede descargarlo desde:",
			unsecure_context: "El contexto de ejecuci&oacute;n no es seguro y no se usar&aacute;n las funciones de cifrado avanzadas.",
			ok: "Aceptar",
		    warning: "Advertencia:"
	  	};
	  	LOCALIZED_STRINGS["gl_ES"] = {
		    access_from_pc: "Acceso desde un PC para realizar o tr&aacute;mite.",
		    android_download_url: "<a href='https://play.google.com/store/apps/details?id=es.gob.afirma'><img alt='Desc&aacute;rgao de Google Play' src='https://play.google.com/intl/en_us/badges/images/generic/es-play-badge-border.png'/></a>",
		    checktime_warn: "Destectouse un desfase horario entre o seu sistema e o servidor. Recom&eacute;ndase corrixilo antes de pulsar Aceptar para continuar.",
		    checktime_err: "Destectouse un desfase horario entre o seu sistema e o servidor. Debe corrixir a hora do seu sistema antes de continuar.",
		    checktime_local_time: "Hora do seu sistema",
		    checktime_server_time: "Hora do servidor",
		    close: "Pechar",
		    contact_admin: "Por favor, informe do erro se o problema persiste: ",
		    error_connecting_autofirma: "Non se puido conectar con Autofirma debido a un problema de comunicaci&oacute;n ou de instalaci&oacute;n do cliente. Se non o tes instalado, p&oacute;dese descargar dende a seguinte ligaz&oacute;n:",
		    error_connecting_client: "Non se puido conectar ao cliente da sinatura debido a un problema de comunicaci&oacute;n ou de instalaci&oacute;n do cliente. Se non o tes instalado, p&oacute;dese descargar dende a seguinte ligaz&oacute;n:",
		    error_connecting_service: "Non se puido conectar ao servizo da aplicaci&oacute;n de sinatura. &Eacute; posible que non poida completar sinaturas electr&oacute;nicas desde esta p&aacute;xina.",
		    error_connecting_server_recovering: "Non se puido conectar ao servizo de aplicaci&oacute;n para recuperar o resultado da operaci&oacute;n",
		    firefox_reinstall_message: "Ser&aacute; necesario instalar ou restaurar Autofirma pecha o navegador e reinicia o proceso.",
		    install_client: "Se o tes instalado ou o acabas de instalar, preme o bot&oacute;n para tentar de novo a operaci&oacute;n.",
		    ios_download_url: "<a href='https://apps.apple.com/us/app/cliente-firma-movil/id627410001?itsct=apps_box_badge&amp;itscg=30200'><img src='https://tools.applemediaservices.com/api/badges/download-on-the-app-store/black/es-es?size=250x83&amp;releaseDate=1381536000' alt='Descarga na App Store'></a>",
		    loading: "Cargando",
		    no_compatible_procedure: "Esta aplicaci&oacute;n non permite asinar desde o navegador en dispositivos m&oacute;biles.",
			pc_download_url: "<a target='_blank' href='https://firmaelectronica.gob.es/gl/ciudadanos/descargas'>Portal de Sinatura Electr&oacute;nica</a>",
		    procedure_from_url: "Podes realizar o tr&aacute;mite dende a seguinte aplicaci&oacute;n:",
		    restore_installation: "Se o tes instalado, podes restaurar a instalaci&oacute;n desde Autofirma en Ferramentas -> Restaurar instalaci&oacute;n.",
		    retry_operation: "Reintento a operaci\u00F3n",
		    timeout_receiving_sign: "Non se puido conectar co cliente que asina. Se non o tes instalado, podes descargalo desde:",
			unsecure_context: "O contexto de execución non é seguro e non se usarán as funcións de cifrado avanzadas.",
		    ok: "Aceptar",
			warning: "Aviso:"
	  	};
		LOCALIZED_STRINGS["va_ES"] = {
			access_from_pc: "Accedisca des d'un PC per a realitzar el tr&agrave;mit.",
			android_download_url: "<a href='https://play.google.com/store/apps/details?id=es.gob.afirma'><img alt='Descarrega-ho de Google Play' src='https://play.google.com/intl/en_us/badges/images/generic/es-play-badge-border.png' style='width: 140px;'/></a>",
			checktime_warn: "S'ha detectat un desfasament horari entre el seu sistema i el servidor. Es recomana que es corregisca abans de polsar Acceptar per a continuar.",
			checktime_err: "S'ha detectat un desfasament horari entre el seu sistema i el servidor. Ha de corregir l'hora del seu sistema i recarregar esta p&agrave;gina abans de continuar.",
			checktime_local_time: "Hora del seu sistema",
			checktime_server_time: "Hora del servidor",
			close: "Tancar",
			contact_admin: "Per favor, informe de l'error si el problema persisteix: ",
			error_connecting_autofirma: "No &eacute;s possible connectar amb Autofirma a causa d'un problema de comunicaci&oacute; o d'instal·laci&oacute; del client. En cas de no tindre-ho instal·lat, pot descarregar-se des del següent enllaç:",
			error_connecting_client: "No &eacute;s possible connectar amb el client de signatura a causa d'un problema de comunicaci&oacute; o d'instal·laci&oacute; del client. En cas de no tindre-ho instal·lat, pot descarregar-se des del següent enllaç:",
			error_connecting_service: "No s'ha pogut connectar amb el servei de l'aplicaci&oacute; de signatura. &eacute;s probable que no puga completar signatures electr&ograve;niques des d'esta p&agrave;gina.",
			error_connecting_server_recovering: "No es va poder connectar amb el servei de l'aplicaci&oacute; per a recuperar el resultat de l'operaci&oacute;.",
			firefox_reinstall_message: "Instal·lar o restaurar Autofirma requerir&agrave; tancar el navegador i reiniciar el tr&agrave;mit.",
			install_client: "<br>Si el t&eacute; instal·lat o l'acaba d'instal·lar, polse el bot&oacute; per a reintentar l'operaci&oacute;.",
			ios_download_url: "<a href='https://apps.apple.com/us/app/cliente-firma-movil/id627410001?itsct=apps_box_badge&amp;itscg=30200'><img src='https://tools.applemediaservices.com/api/badges/download-on-the-app-store/black/es-es?size=250x83&amp;releaseDate=1381536000' alt='Desc&agrave;rrega en l&#27;App Store'></a>",
		    loading: "Carregant",
			no_compatible_procedure: "Esta aplicaci&oacute; no permet signar des del navegador en dispositius m&ograve;bils. ",
			pc_download_url: "<a target='_blank' href='https://firmaelectronica.gob.es/va/ciudadanos/descargas'>Portal de Signatura Electr&ograve;nica</a>",
			procedure_from_url: "Pot realitzar el tr&agrave;mit des de la següent aplicaci&oacute;:",
			restore_installation: "Si el t&eacute; instal·lat, pot restaurar la instal·laci&oacute; des d'Autofirma en Eines -> Restaurar instal·laci&oacute;",
			retry_operation: "Reintentar operaci\u00F3",
			timeout_receiving_sign: "No s'ha pogut connectar amb el client de signatura. Si no el t&eacute; instal·lat, pot descarregar-ho des de:",
			unsecure_context: "El context d'execució no és segur i no s'usaran les funcions de xifrat avançades.",
			ok: "Acceptar",
			warning: "Advertiment:"
		};
		LOCALIZED_STRINGS["ca_ES"] = {
				access_from_pc: "Accedeixi des d'un PC per a realitzar el tr&agrave;mit.",
				android_download_url: "<a href='https://play.google.com/store/apps/details?id=es.gob.afirma'><img alt='Descarrega-ho de Google Play' src='https://play.google.com/intl/en_us/badges/images/generic/es-play-badge-border.png' style='width: 140px;'/></a>",
				checktime_warn: "S'ha detectat un desfasament horari entre el seu sistema i el servidor. Es recomana que es corregeixi abans de pr&eacute;mer Acceptar per a continuar.",
				checktime_err: "S'ha detectat un desfasament horari entre el seu sistema i el servidor. Ha de corregir l'hora del seu sistema i recarregar aquesta p&agrave;gina abans de continuar.",
				checktime_local_time: "Hora del seu sistema",
				checktime_server_time: "Hora del servidor",
				close: "Tancar",
				contact_admin: "Si us plau, informe de l'error si el problema persisteix: ",
				error_connecting_autofirma: "No &eacute;s possible connectar amb Autofirma a causa d'un problema de comunicaci&oacute; o d'instal·laci&oacute; del client. En cas de no tenir-ho instal·lat, pot descarregar-se des del següent enllaç:",
				error_connecting_client: "No &eacute;s possible connectar amb el client de signatura a causa d'un problema de comunicaci&oacute; o d'instal·laci&oacute; del client. En cas de no tenir-ho instal·lat, pot descarregar-se des del següent enllaç:",
				error_connecting_service: "No s'ha pogut connectar amb el servei de l'aplicaci&oacute; de signatura. &eacute;s probable que no pugui completar signatures electr&ograve;niques des d'aquesta p&agrave;gina.",
				error_connecting_server_recovering: "No es va poder connectar amb el servei de l'aplicaci&oacute; per a recuperar el resultat de l'operaci&oacute;.",
				firefox_reinstall_message: "Instal·lar o restaurar Autofirma requerir&agrave; tancar el navegador i reiniciar el tr&agrave;mit.",
				install_client: "<br>Si el t&eacute; instal·lat o l'acaba d'instal·lar, premi el bot&oacute; per a reintentar l'operaci&oacute;.",
				ios_download_url: "<a href='https://apps.apple.com/us/app/cliente-firma-movil/id627410001?itsct=apps_box_badge&amp;itscg=30200'><img src='https://tools.applemediaservices.com/api/badges/download-on-the-app-store/black/es-es?size=250x83&amp;releaseDate=1381536000' alt='Desc&agrave;rrega en l&#27;App Store'></a>",
				loading: "Carregant",
				no_compatible_procedure: "Aquesta aplicaci&oacute; no permet signar des del navegador en dispositius m&ograve;bils. ",
				pc_download_url: "<a target='_blank' href='https://firmaelectronica.gob.es/ca/ciudadanos/descargas'>Portal de Signatura Electr&ograve;nica</a>",
				procedure_from_url: "Pot realitzar el tr&agrave;mit des de la següent aplicaci&oacute;:",
				restore_installation: "Si el t&eacute; instal·lat, pot restaurar la instal·laci&oacute; des d'Autofirma en Eines -> Restaurar instal·laci&oacute;",
				retry_operation: "Reintentar operaci\u00F3",
				timeout_receiving_sign: "No s'ha pogut connectar amb el client de signatura. Si no el t&eacute; instal·lat, pot descarregar-ho des de:",
				unsecure_context: "El context d'execució no és segur i no s'usaran les funcions de xifrat avançades.",
				ok: "Acceptar",
				warning: "Advertiment:"
		};
		LOCALIZED_STRINGS["eu_ES"] = {
				access_from_pc: "Sartu PC batetik tramitea egiteko. ",
				android_download_url: "<a href='https://play.google.com/store/apps/details?id=es.gob.afirma'><img alt='Deskargatu Google Playtik' src='https://play.google.com/intl/en_us/badges/images/generic/es-play-badge-border.png' style='width: 140px;'/></a>",
				checktime_warn: "Zure sistemaren eta zerbitzariaren arteko ordu-desfasea detektatu da. Jarraitzeko, Ados sakatu aurretik zuzentzea gomendatzen da. ",
				checktime_err: "Zure sistemaren eta zerbitzariaren artean ordu-desfase bat detektatu da. Zure sistemaren ordua zuzendu behar duzu, eta orri hau kargatu jarraitu aurretik. ",
				checktime_local_time: "Zure sistemaren ordua",
				checktime_server_time: "Zerbitzariaren ordua",
				close: "Itxi",
				contact_admin: "Mesedez, eman akatsaren berri, arazoak bere horretan jarraitzen badu: ",
				error_connecting_autofirma: "Ezin da Autofirma-rekin konektatu, bezeroaren komunikazio- edo instalazio-arazo bat dela eta. Instalatuta ez baduzu, esteka honetatik deskarga dezakezu:",
				error_connecting_client: "Ezin da bezeroarekin konektatu, komunikazio- edo instalazio-arazo bat dela eta. Instalatuta ez baduzu, esteka honetatik deskarga dezakezu:",
				error_connecting_service: "Ezin izan da sinadura-aplikazioaren zerbitzuarekin konektatu. Litekeena da orrialde honetatik sinadura elektronikorik ezin osatzea. ",
				error_connecting_server_recovering: "Ezin izan da aplikazioaren zerbitzuarekin konektatu eragiketaren emaitza berreskuratzeko. ",
				firefox_reinstall_message: "Autofirma instalatu edo berrezartzeko, nabigatzailea itxi eta izapidea berrabiarazi behar da. ",
				install_client: "<br>Instalatuta baduzu edo instalatu berri baduzu, sakatu botoia eragiketa berriro saiatzeko. ",
				ios_download_url: "<a href='https://apps.apple.com/us/app/cliente-firma-movil/id627410001?itsct=apps_box_badge&amp;itscg=30200'><img src='https://tools.applemediaservices.com/api/badges/download-on-the-app-store/black/es-es?size=250x83&amp;releaseDate=1381536000' alt='Deskargatu App Store-n'></a>",
				loading: "Kargatzen",
				no_compatible_procedure: "Aplikazio honek ez du uzten nabigatzailetik gailu mugikorretan sinatzen. ",
				pc_download_url: "<a target='_blank' href='https://firmaelectronica.gob.es/eu/ciudadanos/descargas'>Sinadura elektronikoaren ataria</a>",
				procedure_from_url: "Tramitea aplikazio honetatik egin dezakezu:",
				restore_installation: "Instalatuta baduzu, instalazioa Autofirma-tik berrezar dezakezu Tresnak aukeran -> Instalazioa leheneratu",
				retry_operation: "Saiatu berriro",
				timeout_receiving_sign: "Ezin izan da konektatu sinadura-bezeroarekin. Instalatuta ez baduzu, hemendik deskarga dezakezu:",
				unsecure_context: "Exekuzio-testuingurua ez da segurua eta ez dira enkriptatze-funtzio aurreratuak erabiliko.",
				ok: "Onartu",
				warning: "Oharra:"
		};
		LOCALIZED_STRINGS["en_US"] = {
				access_from_pc: "Access from a PC to perform the procedure. ",
				android_download_url: "<a href='https://play.google.com/store/apps/details?id=es.gob.afirma'><img alt='Download Google Play' src='https://play.google.com/intl/en_us/badges/images/generic/es-play-badge-border.png' style='width: 140px;'/></a>",
				checktime_warn: "A time lag between your system and the server has been detected. It is recommended that it be corrected before pressing OK to continue. ",
				checktime_err: "A time lag between your system and the server has been detected. You must correct the time of your system and recharge this page before continuing. ",
				checktime_local_time: "Time of your system",
				checktime_server_time: "Server time",
				close: "Close",
				contact_admin: "Please report the error if the problem persists:",
				error_connecting_autofirma: "It is not possible to connect with Autofirma due to a communication or installation problem of the client. If you do not have it installed, you can download it from the following link:",
				error_connecting_client: "It is not possible to connect with the signature client due to a communication or installation problem of the client. If you do not have it installed, you can download it from the following link:",
				error_connecting_service: "It has not been possible to connect with the service of the signature application. You may not be able to complete electronic signatures from this page. ",
				error_connecting_server_recovering: "It was not possible to connect with the application service to recover the result of the operation. ",
				firefox_reinstall_message: "Installing or restoring Autofirma will require closing the browser and restarting the process. ",
				install_client: "<br>If you have it installed or just installed, press the button to retry the operation. ",
				ios_download_url: "<a href='https://apps.apple.com/us/app/cliente-firma-movil/id627410001?itsct=apps_box_badge&amp;itscg=30200'><img src='https://tools.applemediaservices.com/api/badges/download-on-the-app-store/black/es-es?size=250x83&amp;releaseDate=1381536000' alt='Download from App Store'></a>",
				loading: "Loading",
				no_compatible_procedure: "This application does not allow you to sign from your browser on mobile devices. ",
				pc_download_url: "<a target='_blank' href='https://firmaelectronica.gob.es/en/ciudadanos/descargas'>Electronic Signature Portal</a>",
				procedure_from_url: "You can complete the procedure from the following application:",
				restore_installation: "If you have it installed, you can restore the installation from Autofirma on Tools -> Restore Installation",
				retry_operation: "Retry operation",
				timeout_receiving_sign: "It was not possible to connect with the signature client. If you don't have it installed, you can download it from:",
				unsecure_context: "The execution context is not secure and advanced encryption functions will not be used.",
				ok: "Ok",
				warning: "Warning:"
		};

		var DEFAULT_LOCALE = LOCALIZED_STRINGS["es_ES"];

		var currentLocale = DEFAULT_LOCALE;

		var defaultKeyStore = null;

		/* --------------------------------- */
		/* Constantes publicas		         */
		/* --------------------------------- */

		/* Almacenes de certificados */

		var KEYSTORE_WINDOWS = "WINDOWS";

		var KEYSTORE_APPLE = "APPLE";

		var KEYSTORE_PKCS12 = "PKCS12";

		var KEYSTORE_PKCS11 = "PKCS11";

		var KEYSTORE_MOZILLA = "MOZ_UNI";

		var KEYSTORE_SHARED_NSS = "SHARED_NSS";

		var KEYSTORE_JAVA = "JAVA";

		var KEYSTORE_JCEKS = "JCEKS";

		var KEYSTORE_JAVACE = "JAVACE";

		var KEYSTORE_DNIE = "DNIEJAVA";

		/* Valores para la configuracion de la comprobacion de tiempo */

		var CHECKTIME_NO = "CT_NO";

		var CHECKTIME_RECOMMENDED = "CT_RECOMMENDED";

		var CHECKTIME_OBLIGATORY = "CT_OBLIGATORY";

		// Tiempo de espera entre los intentos de conexion con autofirma por WebSocket
		var AUTOFIRMA_LAUNCHING_TIME = 2000;

		// Reintentos de conexion totales para detectar que esta instalado Autofirma por WebSocket
		var AUTOFIRMA_CONNECTION_RETRIES = 15;

		// Variable que se puede configurar para forzar el uso del modo de comunicacion por servidor intermedio
		// entre la pagina web y Autofirma
		var forceWSMode = false;
		
		// Puerto menor del rango de puertos seleccionable
		var minPort;
		
		// Puerto mayor del rango de puertos seleccionable
		var maxPort;
		
		// Version minima del Cliente que se requiere
		var minimumClientVersion;
		
		// Peticion JSON
		var jsonRequest = null;
		
		// Variable que configura la firma de lotes monofasica si se pone a true
		var localBatchProcess = false;
		
		// Metodo para llamar al cliente de firma
		var execAppIntent;

		// Metodo para llamar al servidor intermedio
		var waitAppAndProcessRequest;

		// Metodo para enviar eco
		var sendEcho;
		
		// Indica si hay errores o no en las comprobaciones de los servicios cuando se use servidor intermedio
		var isErrorCheckingServices = false;
		
		// Indica si es un tramite compatible con dispositivos moviles
		var isCompatibleProcedure = true;
		
		// Indica si se ha hecho una comprobacion de los servicios o no
		var isCheckedServices = false;
		
		// Contador con las llamadas realizadas al metodo para comprobar el estado de los servicios
		var counterCallService = 0;

        /**
         * Indica si el navegador soporta WebSockets.
         */
        function isWebSocketsSupported() {
        	return 'WebSocket' in window || 'MozWebSocket' in window;
        }

		/** Comprueba si una cadena de texto es una URL (http/https). La alternativa implicaria ser un Base64. */ 
		function isValidUrl(data) { 
			return data != null && data.length > "https://".length &&
				("http:" === data.substring(0, 5) || "https:" === data.substring(0, 6));
		}

		var downloadSuccessFunction = null;
		var downloadErrorFunction = null;
		var downloadTypeData = null;
		
		/* Tipos de dialogos de advertencia */
		var WARNING_INSECURE_CONTEXT = 1;
		
		/* Tipos de errores para mostrar en los dialogos */
		var ERROR_CONNECTING_AFIRMA = 1;
		var ERROR_NO_COMPATIBLE_PROCEDURE = 2;
		var ERROR_CONNECTING_SERVICE = 3;
		var ERROR_CHECKING_SERVICE = 4;
		
		/* Codigos de error */
		var ErrorCode = {
		  Internal: {
			CIPHERING_ERROR: {
			  code: "AS200007", message: "Error al cifrar los datos para el envio al cliente de firma"
			},
			DECIPHERING_ERROR: {
			  code: "AS200008", message: "Error al descifrar los datos recibidos del cliente de firma"
			},
			BROWSER_CANT_PREPROCESS: {
		      code: "AS220005", message: "Su navegador no permite preprocesar los datos que desea tratar"
		    },
		    WEBSOCKET_INVALID_RESP: {
		      code: "AS220006", message: "Respuesta no valida"
		    },
		    BROWSER_CANT_RECOVER_RESULT: {
		      code: "AS220007", message: "Su navegador no permite obtener el resultado de la operacion"
    		}
		  },
		  ThirdParty: {
		    UPLOADING_TO_SERVER: {
		      code: "AS300302", message: "Ocurrio un error al enviar los datos al servicio intermedio para la comunicacion con la aplicacion nativa"
		    }
		  },
		  Communication: {
		    CANT_CONNECT_SERVER: {
		      code: "AS400003",
		      message: "No se pudo conectar con el servidor remoto"
		    },
		    WEBSOCKET_CLOSE: {
		      code: "AS420002", message: "Autofirma se ha cerrado o ha cerrado el websocket de comunicacion"
		    },
		    SOCKET_CONNECTING_APP: {
		      code: "AS420503", message: "Se ha perdido la conexion con la aplicacion Autofirma"
		    },
		    SOCKET_NETWORK_ERROR: {
		      code: "AS420504", message: "Ocurrio un error de red en la llamada al servicio de firma"
		    },
		    WEBSERVER_NETWORK_ERROR: {
		      code: "AS420505", message: "Ocurrio un error de red en la llamada al servicio de firma"
		    }
		  },
		  Functional: {
		    CANCELLED_OP: {
			  code: "AS500001", message: "Operacion cancelada por el usuario"
			},
			UPLOAD_FILE_SERVER: {
			  code: "AS500008",
			  message: "La operacion de carga de fichero no esta disponible por servidor intermedio"
			},
			UPLOAD_MULTIPLE_FILE_SERVER: {
			  code: "AS500009",
			  message: "La operacion de carga de multiples ficheros no esta disponible por servidor intermedio"
			},
			NON_OPERATIVE_JS_METHOD: {
			  code: "AS500010", message: "El metodo JavaScript no se encuentra operativo"
			},
			SIGN_AND_SAVE_NOT_SUPPORTED: {
			  code: "AS500011",
			  message: "La operacion de firma y guardado no esta soportada por los clientes moviles"
			}
		  },
		  Request: {
		    RETRIEVE_URL_NOT_FOUND: {
		      code: "AS600101", message: "No se ha indicado la direccion del servlet para la recuperacion de datos"
		    },
		    STORAGE_URL_NOT_FOUND: {
		      code: "AS600102", message: "No se ha indicado la direccion del servlet para el guardado de datos"
		    },
		    TOO_LONG_URL : {
		      code: "AS620014", message: "La URL de invocacion al servicio de firma es demasiado larga"
		    },
		    UPLOADING_TO_APP : {
		      code: "AS620015", message: "Ocurrio un error al enviar los datos a la aplicacion nativa"
		    },
		    WEBSOCKET_INVOICE_APP : {
		      code: "AS620017", message: "Ha ocurrido un error al intentar invocar a la aplicacion nativa mediante websocket"
		    },
		    WEBSOCKET_MEMORY_ERROR : {
		      code: "AS620018", message: "El fichero que se pretende firmar o guardar excede de la memoria disponible para aplicacion"
		    },
		    WEBSOCKET_UNKNOWN_ERROR : {
		      code: "AS620019", message: "Error desconocido"
		    },
		    SOCKET_INVOICE_APP : {
		      code: "AS620020", message: "Ha ocurrido un error al intentar invocar a la aplicacion nativa mediante socket"
		    },
		    SOCKET_MEMORY_ERROR : {
		      code: "AS620021", message: "Problema de memoria en servidor"
		    },
		    SOCKET_UNKNOWN_ERROR : {
		      code: "AS620022", message: "Error desconocido"
		    },
		    WEBSERVER_INVOICE_APP : {
		      code: "AS620023", message: "Ha ocurrido un error al intentar invocar a la aplicacion nativa mediante servidor intermedio"
		    },
		    WEBSERVER_INVOICE_APP_TIMEOUT : {
		      code: "AS620024", message: "El tiempo para la recepcion de la firma por la pagina web ha expirado"
		    },
		    WEBSERVER_ERROR_CONNECTING_SERVICE : {
		      code: "AS620025", message: "Error al conectar con el servicio de la aplicacion para recuperar el resultado de la operacion"
		    }
		  }
		};
		
		
		/**
		 * Realiza la descarga de datos de una URL y, una vez termina, llama al metodo
		 * successFunction pasandole los datos descargados en base 64, o errorFunction,
		 * si fallo en la descarga, al que se pasa el error que produjo el problema.
		 */
		function downloadRemoteData(url, successFunction, errorFunction) {
			
			downloadSuccessFunction = successFunction;
			downloadErrorFunction = errorFunction;
			
			var httpRequest = getHttpRequest();
			httpRequest.open("GET", url, true);
			
			// new browsers (XMLHttpRequest2-compliant)
			if ('responseType' in httpRequest && !!Uint8Array) {
				httpRequest.responseType = 'arraybuffer';
				downloadTypeData = 'arraybuffer';
			}
			// old browsers (XMLHttpRequest-compliant)
			else
				if ('overrideMimeType' in httpRequest) {
				httpRequest.overrideMimeType('text\/plain; charset=x-user-defined');
				downloadTypeData = 'string';
			}
			// IE9 (Microsoft.XMLHTTP-compliant)
			else {
				httpRequest.setRequestHeader('Accept-Charset', 'x-user-defined');
				downloadTypeData = 'bytearray';
			}
			
			// shim for onload for old IE
			if (!('onload' in httpRequest)) {
				httpRequest.onreadystatechange = function () {
					if (this.readyState === 4) {
						this.onload();
					}
				};
			}

			httpRequest.onload = function () {
				if (httpRequest.readyState == 4 && httpRequest.status == 200) {
					if (downloadSuccessFunction) {

						// emulating response field for IE9
						if (!('response' in this)) {
							this.response = new VBArray(this.responseBody).toArray();
						}

						var b64;
						if (downloadTypeData == 'arraybuffer') {
							b64 = Base64.encodeArrayBuffer(this.response);
						}
						else if (downloadTypeData == 'bytearray') { 
							b64 = Base64.encodeByteArray(this.response);
						}
						else if (downloadTypeData == 'string') {
							b64 = Base64.encode(this.response);
						}
						else {
							this.onerror(new Error("No se conoce el modo usado para la descarga de los datos"));
						}
						downloadSuccessFunction(b64);
					}
				}
			}
			try {
				httpRequest.onerror = function(e) {
					if (downloadErrorFunction) {
						downloadErrorFunction(e);
					}
				}
			}
			catch (e) {
				// Vacio
			}
			httpRequest.send();
		}
		
		function getHttpRequest() {
            var xmlHttp = null;
            
        	/* Si se cargo Ajax, puede haber modificado el funcionamiento de la clase XMLHttpRequest,
        	 * asi que vemos si el propio Ajax (Sarissa) guarda la implementacion original; si no,
        	 * usamos la implementacion por defecto que la habremos guardado al principio del script
        	 * en la variable originalXMLHttpRequest. Es importante que se haya cargado este script
        	 * antes que el de Ajax o esta opcion no tendra resultado */
            if (typeof XMLHttpRequest != "undefined") {	// Navegadores actuales
                if (typeof Sarissa !== 'undefined' && Sarissa.originalXMLHttpRequest) {
                	xmlHttp = new Sarissa.originalXMLHttpRequest();
                } else {
                	xmlHttp = new originalXMLHttpRequest();
                }
            } else if (typeof window.ActiveXObject != "undefined") {	// Internet Explorer antiguos
                try {
                    xmlHttp = new ActiveXObject("Msxml2.XMLHTTP.4.0");
                } catch (e) {
                    try {
                        xmlHttp = new ActiveXObject("MSXML2.XMLHTTP");
                    } catch (e) {
                        try {
                            xmlHttp = new ActiveXObject("Microsoft.XMLHTTP");
                        } catch (e) {
                            xmlHttp = null;
                        }
                    }
                }
            }
            return xmlHttp;
		}

		/** Permite establecer que la comunicacion con Autofirma sea a traves
		 * del servidor intermedio. */
		var setForceWSMode = function (force) {
			forceWSMode = force;
		}
		
		/**
		 * Establece la version minima de Autofirma que se debe ejecutar.
		 */
		var setMinimumClientVersion = function (version) {
			minimumClientVersion = version;
		}
		
        /**
         * DEPRECADO - Siempre devuelve true.
         * Informaba de si el usuario necesitaba instalar la aplicacion nativa para
         * completar el proceso de firma. Ahora siempre es necesario.
         */
        function needNativeAppInstalled() {
        	return true;
        }

        /**
         * DEPRECADO - Siempre devuelve false.
         * Determinaba si se realizaba un despliegue JNLP de Autofirma WebStart.
         * Ahora nunca se usa Autofirma WebStart.
         */
        function isJNLP() {
        	return false;
        }
		
		/** DEPRECADO - No tiene efecto.<br>
		 * Permitia forzar el uso de la aplicacion nativa de firma en lugar del MiniApplet.
		 * Ahora nunca se usa el MiniApplet. */
		var setForceAFirma = function () { }

		/** DEPRECADO - No tiene efecto.<br>
		 * Establece la direccion servicio para la generacion del JNLP de
		 * carga de Autofirma. Ahora nunca se usa Autofirma WebStart. */
		var setJnlpService = function () { }
		
		/** Permite habilitar la comprobacion de la hora local contra la hora del servidor y
		 * establecer un tiempo maximo permitido y el comportamiento si se supera.
		 * Parametros:
		 *  - checkType:	Tipo de comprobacion. Admite los valores CT_NO, CT_RECOMMENDED y CT_OBLIGATORY.
		 *  - maxMillis:	Tiempo maximo de desfase en milisegundos.
		 *  - checkURL:		URL contra la que se realizara la peticion para obtener la hora. Si no se
		 *  				indica, se usara una pagina web aleatoria dentro del propio dominio.
		 * Cuando el HTML es local, no se realiza ningun tipo de comprobacion.
		 */
		var checkTime = function (checkType, maxMillis, checkURL) {

			if (!checkType || checkType == CHECKTIME_NO || (!!maxMillis && maxMillis <= 0)) {
				return;
			}

			// Si no se establecio un tiempo de desfase, se tomaran 5 minutos 
			if (!maxMillis) {
				maxMillis = 300000;
			}
			
			try {
				// Si checkURL existe mandamos la peticion ahi, en caso contrario nos inventamos una url.
				var URL;
				if (!!checkURL) {
					URL = checkURL;
				}
				else {
					URL = document.URL + '/' + Math.random();
				}
				// Hacemos una llamada al servidor para conocer su hora
				var xhr = getHttpRequest(); 
				xhr.open('GET', URL, false); 
				xhr.send();
	
				// Recogemos la hora local, nada mas obtener la respuesta del servidor
				var clientDate = new Date();

				// Tomamos la hora a partir de la respuesta del servidor. Si esta es 0, estamos en local
				var serverDate = new Date(xhr.getResponseHeader("Date"));
				if (serverDate == null || serverDate.getTime() == 0) {
					// No hacemos nada si estamos en local 
					return;
				}

				// Evaluamos la desincronizacion
				console.log("Hora cliente: " + clientDate);
				console.log("Hora servidor: " + serverDate);
				
				var delay =  Math.abs(clientDate.getTime() - serverDate.getTime());
				if (delay > maxMillis) {
					 if (checkType == CHECKTIME_RECOMMENDED) {
						 alert(currentLocale.checktime_warn +
								 "\n" + currentLocale.checktime_local_time + ": " + clientDate.toLocaleString() +
								 "\n" + currentLocale.checktime_server_time + ": " + serverDate.toLocaleString());
					 }
					 else if (checkType == CHECKTIME_OBLIGATORY) {
						 severeTimeDelay = true;
						 alert(currentLocale.checktime_err +
								 "\n" + currentLocale.checktime_local_time + ": " + clientDate.toLocaleString() +
								 "\n" + currentLocale.checktime_server_time + ": " + serverDate.toLocaleString());
					 }
				}
			}
			catch (e) {
				console.log("Error en la obtencion de la hora del servidor: " + e);
				return;
			}
		}

		/** Obtiene el nombre del almacen que corresponde al presente navegador o, si se debe acceder
		 * al almacen del sistema, se devuelve null. */
		function getDefaultKeystore() {
			if(Platform.isFirefox()){
				return KEYSTORE_MOZILLA;
			}
			return null;
		}
		
		/** Establece el almacen. */
		var setKeyStore = function (ksType) {
			clienteFirma.setKeyStore(ksType != null ? ksType : defaultKeyStore);
			
			// Al haber cambiado el almacen, el certificado dejara de estar fijado
			resetStickySignatory = true;
			
		}
		
		/** Establece el nombre de aplicacion o dominio desde el que se realiza la llamada. */
		var setAppName = function (name) {
			appName = encodeURIComponent(name);
		}
		
		/** Establece el tiempo de espera en milisegundos para la lectura de llamadas a servicios. */
		var setServiceTimeout = function (timeoutMs) {
			serviceTimeout = timeoutMs;
		}
		
		/** Indica si Autofirma debe de mostrar su dialogo de carga o no. */
		var enableProgressDialog = function (showDlg) {
			showDialog = showDlg;
		}
		
		var selectCertificate = function (params, successCallback, errorCallback) {
			clienteFirma.selectCertificate(params, successCallback, errorCallback);
			resetStickySignatory = false;
		}

		var sign = function (dataB64, algorithm, format, params, successCallback, errorCallback) {
			clienteFirma.sign(dataB64, algorithm, format, params, successCallback, errorCallback);
			resetStickySignatory = false;
		}

		var coSign = function (signB64, dataB64, algorithm, format, params, successCallback, errorCallback) {
			// El cliente de firma no soporta la cofirma en la que se proporcionan los datos. Esto impide
			// que se pueda cofirmar una firma CAdES explicita con un algoritmo de firma distinto al de la
			// firmar original
			clienteFirma.coSign(signB64, algorithm, format, params, successCallback, errorCallback);
			resetStickySignatory = false;
		}
		
		var cosign = function (signB64, algorithm, format, params, successCallback, errorCallback) {
			clienteFirma.coSign(signB64, algorithm, format, params, successCallback, errorCallback);
			resetStickySignatory = false;
		}
		
		var counterSign = function (signB64, algorithm, format, params, successCallback, errorCallback) {
			clienteFirma.counterSign(signB64, algorithm, format, params, successCallback, errorCallback);
			resetStickySignatory = false;
		}
		
		var signAndSaveToFile = function (operationId, dataB64, algorithm, format, params, outputFileName, successCallback, errorCallback) {
			clienteFirma.signAndSaveToFile(operationId, dataB64, algorithm, format, params, outputFileName, successCallback, errorCallback);
			resetStickySignatory = false;
		}

		var signBatchXML = function (batchB64, batchPreSignerUrl, batchPostSignerUrl, params, successCallback, errorCallback) {
			clienteFirma.signBatchXML(batchB64, batchPreSignerUrl, batchPostSignerUrl, params, successCallback, errorCallback);
			resetStickySignatory = false;
		}
		
		var createBatch = function (algorithm, format, suboperation, extraparams) { 
			var batchConfig = new Object();
			batchConfig.algorithm = algorithm; 
			batchConfig.format = format;
			batchConfig.suboperation = suboperation;
			if (!!extraparams) { 
				batchConfig.extraparams = Base64.encode(extraparams);
			}

			batchConfig.singlesigns = new Array(); 
			
			jsonRequest = batchConfig;
		}
		
		var addDocumentToBatch = function (id, datareference, format, suboperation, extraparams) {
			
			if (!id || datareference == null) { 
				throw new Error("No se ha indicado el id o datareference de la firma");
			} else if (!jsonRequest) {
				throw new Error("No hay ningun lote creado. Es necesario crear uno antes de agregar firmas");
			}
			
			//Se comprueba de que no existan IDs repetidos dentro del lote.
			AfirmaUtils.checkExistingId(jsonRequest.singlesigns, id);
			
			var singleSign = new Object();
			
			singleSign.id = id;
			singleSign.datareference = datareference;
			if (!!format) { 
				singleSign.format = format; 
			}
			if (!!suboperation) { 
				singleSign.suboperation = suboperation; 
			}
			if (!!extraparams) { 
				singleSign.extraparams = Base64.encode(extraparams); 
			}
			jsonRequest.singlesigns.push(singleSign);
		}
		
		var setLocalBatchProcess = function (isLocalBatchProcess) {
			localBatchProcess = isLocalBatchProcess;
		}
		
		var signBatchJSON = function (stopOnError, batchPreSignerUrl, batchPostSignerUrl, certFilters, successCallback, errorCallback) {
			
			if (!jsonRequest) {
				throw new Error("No hay ningun lote creado. Es necesario crear uno antes de firmar.");
			}
			
			jsonRequest.stoponerror = stopOnError;
			
			var jsonRequestB64 = Base64.encode(JSON.stringify(jsonRequest), true);
			
			clienteFirma.signBatchJSON(jsonRequestB64, batchPreSignerUrl, batchPostSignerUrl, certFilters, successCallback, errorCallback);
			jsonRequest = null;
			resetStickySignatory = false;
		}
				
		var getBase64FromText = function (plainText) {
			return plainText != null ? Base64.encode(plainText) : null;
		}

		var getTextFromBase64 = function (dataB64) {
			return dataB64 != null ? Base64.decode(dataB64) : null;
		}

		var saveDataToFile = function (dataB64, title, fileName, extension, description, successCallback, errorCallback) {
			clienteFirma.saveDataToFile(dataB64, title, fileName, extension, description, successCallback, errorCallback);
		}

		var getFileNameContentBase64 = function (title, extensions, description, filePath, successCallback, errorCallback) {
			clienteFirma.getFileNameContentBase64(title, extensions, description, filePath, successCallback, errorCallback)
		}

		var getMultiFileNameContentBase64 = function (title, extensions, description, filePath, successCallback, errorCallback) {
			clienteFirma.getMultiFileNameContentBase64(title, extensions, description, filePath, successCallback, errorCallback)
		}
		
		var getCurrentLog = function (successCallback, errorCallback) {
			if (!!errorCallback) {
				errorCallback("java.lang.UnsupportedOperationException", ErrorCode.Functional.NON_OPERATIVE_JS_METHOD.message, ErrorCode.Functional.NON_OPERATIVE_JS_METHOD.code);
				return;
			}
		}

		var echo = function () {
			return clienteFirma.echo();
		}

		/**
		 * Establece el valor de la variable "stickySignatory" que permite fijar
		 * un certicado seleccionado para futuras invocaciones, de modo que no
		 * sea necesario volver a seleccionarlo mientras el valor sea true o
		 * caduque la conexion en caso de invocacion por protocolo/socket
		 */
		var setStickySignatory = function(sticky) {
			
			// Si estaba activada la fijacion de certificado y ahora se desactiva,
			// se pedira expresamente al cliente que no lo deje fijado
			if (stickySignatory && !sticky) {
				resetStickySignatory = true;
			}
			
			// Se establecera la variable con el valor seleccionado para su
			// posterior uso en cada invocacion por protocolo
			stickySignatory = sticky;
		}

		var setLocale = function (locale) {
			currentLocale = (!locale || !LOCALIZED_STRINGS[locale]) ? DEFAULT_LOCALE : LOCALIZED_STRINGS[locale]; 
		}

		var setLocaleMessages = function (localeMessages) {
			currentLocale = !localeMessages ? DEFAULT_LOCALE : localeMessages; 
		}

		var getErrorMessage = function () {
			return clienteFirma.getErrorMessage();
		}

		var getErrorType = function () {
			return clienteFirma.getErrorType();
		}
		
		var getErrorCode = function () {
			return clienteFirma.getErrorCode();
		}
		
		var getErrorCodeNumber = function () {
			return clienteFirma.getErrorCodeNumber();
		}
		
		var setServlets = function(storageServlet, retrieverServlet) {
			
			Dialog.disposeSupportDialog();
			
			if (forceWSMode || Platform.isIOS() || Platform.isAndroid()) {
				checkComunicationServices(storageServlet, retrieverServlet, false);
			}
	
			storageServletAddress = storageServlet;
			retrieverServletAddress = retrieverServlet;
	
			if (clienteFirma && clienteFirma.setServlets) {
				clienteFirma.setServlets(storageServlet, retrieverServlet);
			}
		}
		
		/**
		 * Comprueba que tanto el servicio de almacenamiento como el de recuperaci&oacute;n
		 * funcionen correctamente. Si es un dispositivo m&oacute;vil, se indicar&aacute; que es
		 * un tr&aacute;mite incompatible.
		 */
		var checkComunicationServices = function (storageAddress, retrieverAddress, isCheckingCompatibleProcedure) {
			
			// Si ya se esta mostrando un dialogo quiere decir que ya se ha iniciado alguna operacion,
			// por lo que no se realizara la validacion de los servicios para evitar confusiones al usuario
			
			if (!!document.getElementById("afirmaSupportDialog")) {
				return;
			}
			
			// Comprobamos la conexion con el servcio de almacenamiento
			var httpStorageRequest = getHttpRequest();
			if (!httpStorageRequest) {
				throw new Error("java.lang.Exception", "Su navegador no permite preprocesar los datos que desea tratar");
			}
			
			var callOrder = ++counterCallService;
			
			httpStorageRequest.open("GET", storageAddress + "?op=check", true);
			httpStorageRequest.setRequestHeader("Content-type", "application/x-www-form-urlencoded");

			httpStorageRequest.onreadystatechange = function() {
				if (httpStorageRequest.readyState == 4) {
					if (httpStorageRequest.status == 200) {
						isErrorCheckingServices = false;
						isCompatibleProcedure = true;
						console.log('Conexion correcta con el servicio de almacenamiento');
					}
					else if (callOrder == counterCallService) {
						isErrorCheckingServices = true;
						if (!!isCheckingCompatibleProcedure) {
							isCompatibleProcedure = false;
							Dialog.showErrorDialog(ERROR_NO_COMPATIBLE_PROCEDURE);
						} else {
							isCompatibleProcedure = true;
							Dialog.showErrorDialog(ERROR_CHECKING_SERVICE);
						}
					}
				}
			}
			
			httpStorageRequest.send("");
				
			// Comprobamos la conexion con el servicio de recuperacion
			var httpRetrieveRequest = getHttpRequest();
			httpRetrieveRequest.open("GET", retrieverAddress + "?op=check", true);
			httpRetrieveRequest.setRequestHeader("Content-type", "application/x-www-form-urlencoded");
	
			httpRetrieveRequest.onreadystatechange = function() {
				if (httpRetrieveRequest.readyState == 4) {
					if (httpRetrieveRequest.status == 200) {
						isErrorCheckingServices = false;
						isCompatibleProcedure = true;
						console.log('Conexion correcta con el servicio de recuperacion');
					}
					else if (callOrder == counterCallService) {
						isErrorCheckingServices = true;
						if (!!isCheckingCompatibleProcedure) {
							isCompatibleProcedure = false;
							Dialog.showErrorDialog(ERROR_NO_COMPATIBLE_PROCEDURE);
						} else {
							isCompatibleProcedure = true;
							Dialog.showErrorDialog(ERROR_CHECKING_SERVICE);
						}
					}
				}
			}			

			httpRetrieveRequest.send("");		
			
			isCheckedServices = true;			
		}

		/**
		 * Establece el rango del que se obtendran los puertos aleatorios.
		 * Los valores fuera de rango se ajustaran al rango maximo y si solo
		 * se indica un valor se solo ese o el valor mas cercano del rango
		 * valido si ese no lo fuera.
		 */
		var setPortRange = function (minRangeLimit,  maxRangeLimit) {
			
			var MIN_PORT = 1024;
			var MAX_PORT = 65535;
			
			// Establecemos los limites del rango
			minPort = !!minRangeLimit && minRangeLimit >= MIN_PORT && minRangeLimit <= MAX_PORT
				? minRangeLimit
				: MIN_PORT;
			maxPort = !!maxRangeLimit 
				? (maxRangeLimit <= MAX_PORT && maxRangeLimit >= minPort ? maxRangeLimit : MAX_PORT) 
				: (!!minRangeLimit && minRangeLimit == minPort ? minPort : MAX_PORT);
			
			if (clienteFirma && clienteFirma.setPortRange) {
				clienteFirma.setPortRange(minPort, maxPort);
			}
		}

		/**
		 * Abre una URL en el navegador.
		 * @param url URL que se desea abrir.
		 */
		function openUrl (url) {
						
			// Usamos el modo de invocacion mas apropiado segun el entorno
			
			// Redireccion del navegador
			if (Platform.isChrome() || Platform.isIOS() || (Platform.isAndroid() && Platform.isFirefox())) {
				// Usamos document.location porque tiene mejor soporte por los navegadores que
				// window.location que es el mecanismo estandar
				document.location = url;
			}
			// Apertura de un IFrame
			else {

				// Si ya existe el iframe, lo eliminamos para despues volverlo a crear 
				if (document.getElementById("iframeAfirma") != null) {
					try {
						var element = document.getElementById("iframeAfirma");
						element.outerHTML = "";
						delete element;
					}
					catch (e) {
						// No hacemos nada
					}
				}

				// En el caso de ser una version de internet Explorer que soportase la deteccion de aplicaciones
				// capaces de manejar el protocolo, aprovechamos esta caracteristica (Internet Explorer para Windows 8 Modern UI)

				if (navigator.msLaunchUri) {
					navigator.msLaunchUri(
							url,
							null,
							function() {
								// Bloqueamos la conexion para evitar que se sigan haciendo comprobaciones
								wrongInstallation = true;
							}
					);
				}
				else {
					// Abrimos la URL por medio de un iframe
					openUrlWithIframe(url);
				}
				
			}
		}

		/**
		 * Llama a la aplicacion de firma por medio de un iframe.
		 * @param url URL de invocacion.
		 */
		function openUrlWithIframe (url) {
			var iframeElem = document.createElement("iframe");

			var idAttr = document.createAttribute("id");
			idAttr.value = "iframeAfirma";
			iframeElem.setAttributeNode(idAttr);

			var srcAttr = document.createAttribute("src");
			srcAttr.value = url;
			iframeElem.setAttributeNode(srcAttr);

			var heightAttr = document.createAttribute("height");
			heightAttr.value = 1;
			iframeElem.setAttributeNode(heightAttr);

			var widthAttr = document.createAttribute("width");
			widthAttr.value = 1;
			iframeElem.setAttributeNode(widthAttr);
			
			// Ocultamos el frame en los sistemas en los que podemos mediante CSS
			if (!Platform.isInternetExplorer7orLower()) {
				var styleAttr = document.createAttribute("style");
				styleAttr.value = "display: none;";
				iframeElem.setAttributeNode(styleAttr);
			}

			document.body.appendChild(iframeElem);				
		}

		/**
		 * Crea e inicializa el objeto JavaScript encargado de transmitir las
		 * operaciones al cliente de firma. La comunicacion con el cliente de
		 * se realizara mediante websocket cuando:
		 *  - El sistema operativo no sea Android.
		 *  - El sistema operativo no sea iOS.
		 *  - El navegador web soporte websocket.
		 *  - No se fuerce el uso del servidor intermedio.
		 * En caso contrario, la comunicacion se realizara mediante un servidor intermedio (salvo
		 * con internet Explorer 10 y anteriores que trataran la comunicacion por sockets).
		 */
		function cargarAppAfirma(clientAddress, keystore) {
									
			if (!!Dialog.isEnabled()) {
				loadSupportDialogStyles();
			}			
								
			// Comprobamos que no haya un desfase horario declarado como grave y
			// abortamos la carga en ese caso
			if (severeTimeDelay) {
				if (console && console.log) {
					console.log("Se ha detectado un desfase grave entre la hora del sistema y la del servidor. " +
							"Se cancela la carga del cliente de firma");
				}
				return;
			}
			
			// Si se fuerza el uso de servidor intermedio o estamos en un dispositivo movil,
			// usamos servidor intermedio
			if (forceWSMode || Platform.isIOS() || Platform.isAndroid()) {
				clienteFirma = new AppAfirmaJSWebService(clientAddress, window, undefined);
				if (!!storageServletAddress || !!retrieverServletAddress) {
					clienteFirma.setServlets(storageServletAddress, retrieverServletAddress);
				}
				if (!isCheckedServices) {
					checkServletsConfig(clientAddress);
				}
			}
			// Si podemos utilizar un WebSocket local y no estamos en Internet Explorer
			// (en el que no podemos asegurar el funcionamiento si se encuentra habilitada
			// una opcion de red concreta), ni en un Firefox antiguo (con el que las llamadas
			// multiples pueden dar problemas despues de los cambios para VDI) usamos WebSockets 
			else if (isWebSocketsSupported() && !Platform.isInternetExplorer() && !Platform.isFirefox60orLower()) {
				clienteFirma = new AppAfirmaWebSocketClient(window, undefined);
				// Si se establecio un rango de puertos, lo trasladamos al cliente
				if (!!minPort) {
					clienteFirma.setPortRange(minPort, maxPort);
				}
			}
			// Si no se esta en una version antigua de Internet Explorer, Firefox o Safari
			else if (!Platform.isInternetExplorer10orLower() && !Platform.isSafari10()) {
				clienteFirma = new AppAfirmaJSSocket(clientAddress, window, undefined);
				// Si se establecio un rango de puertos, lo trasladamos al cliente
				if (!!minPort) {
					clienteFirma.setPortRange(minPort, maxPort);
				}
			}
			// En cualquier otro caso, usaremos servidor intermedio
			else {
				clienteFirma = new AppAfirmaJSWebService(clientAddress, window, undefined);
				if (!!storageServletAddress || !!retrieverServletAddress) {
					clienteFirma.setServlets(storageServletAddress, retrieverServletAddress);
				}
				if (!isCheckedServices) {
					checkServletsConfig(clientAddress);
				}
			}
			
			if (!keystore) {
				keystore = getDefaultKeystore();
			}
			clienteFirma.setKeyStore(keystore);
		}
		
		/** Carga los estilos por defecto del dialogo de soporte de manera responsiva */
	  	function loadSupportDialogStyles() {
		    var styles = "\
		        /* Backdrop que siempre ocupa todo el viewport y centra el modal */\
		        .afirma-modal-backdrop {\
		            position: fixed;\
		            top: 0;\
		            left: 0;\
		            width: 100vw;\
		            height: 100vh;\
		            background: rgba(0, 0, 0, 0.6);\
		            z-index: 9990;\
		            display: flex;\
		            align-items: center;\
		            justify-content: center;\
		            box-sizing: border-box;\
		        }\
		        /* Contenedor principal del dialogo */\
		        .afirma-modal-container {\
		            background-color: #ffffff;\
		            border-radius: 8px;\
		            padding: 20px;\
		            box-shadow: 0 0px 15px 2px rgb(0 0 0 / 50%);\
		            width: 90%;\
		            max-width: 500px;\
		            max-height: 90vh;\
		            overflow-y: auto;\
		            box-sizing: border-box;\
		            display: flex;\
		            flex-direction: column;\
		            align-items: center;\
		            text-align: center;\
		        }\
		        /* Ajuste para pantallas mas grandes */\
		        @media (min-width: 600px) {\
		            .afirma-modal-container {\
		                width: 500px;\
		            }\
		            /* En pantallas grandes, botones en columna */\
		            .afirma-modal-button-container {\
		              display: flex;\
		              flex-direction: row !important;\
		              justify-content: flex-end;\
		            }\
					\
		            .afirma-modal-button-container button {\
		              margin: 0 0.5rem 0 0;\
		          }\
		        }\
		        /* Panel de contenido: logo + texto */\
		        .afirma-modal-message-panel {\
		            display: flex;\
		            flex-direction: column;\
		            align-items: center;\
		        }\
		        /* Logo (reutiliza la clase existente) */\
		        .afirma-modal-logo {\
		            width: 15%;\
		            min-width: 64px;\
		            height: 64px;\
		            background-image: url(data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAEAAAABACAYAAACqaXHeAAABg2lDQ1BJQ0MgcHJvZmlsZQAAKJF9kT1Iw0AcxV9TpaJVBzuIOGSoTnZRkY6likWwUNoKrTqYXPoFTRqSFBdHwbXg4Mdi1cHFWVcHV0EQ/ABxF5wUXaTE/yWFFjEeHPfj3b3H3TtAaFaZavbEAFWzjHQiLubyq2LgFQL8GMAQohIz9WRmMQvP8XUPH1/vIjzL+9yfY1ApmAzwicQxphsW8Qbx3Kalc94nDrGypBCfE08ZdEHiR67LLr9xLjks8MyQkU3PE4eIxVIXy13MyoZKPEscVlSN8oWcywrnLc5qtc7a9+QvDBa0lQzXaY4jgSUkkYIIGXVUUIWFCK0aKSbStB/38I85/hS5ZHJVwMixgBpUSI4f/A9+d2sWZ6bdpGAc6H2x7Y8JILALtBq2/X1s260TwP8MXGkdf60JRD9Jb3S08BEwvA1cXHc0eQ+43AFGn3TJkBzJT1MoFoH3M/qmPDByC/Svub2193H6AGSpq+Ub4OAQmCxR9rrHu/u6e/v3TLu/H5arcrVRvvChAAAABmJLR0QA/wD/AP+gvaeTAAAACXBIWXMAAC4jAAAuIwF4pT92AAAAB3RJTUUH6QIDCxUWWt6gwAAAABl0RVh0Q29tbWVudABDcmVhdGVkIHdpdGggR0lNUFeBDhcAAAR1SURBVHja7ZtNiFtVFMd/5+XVacGCHyuno9jaDwcZpZOXmY5m4hTGliKIFoqKFnQhKgjWRS0IikhFcCVYETeKDCjYhQpSEXRC5sXUkgxdVAXRWnShCxdarRTG5B0Xk5E2ZJLcmzd3XjLeZfJezrm/e8+5/3PeC6zxIavtQCHNiCc8dJlTA7yc/ZK/XNj3VxtAymNYlSOXfqYXKQKfuLDvJXIXCtOujK86gEibAtizZgBI8zw0XMxwS18CKIyxuRgwUxhnG4Bo80Qcwf19CUCURxUe9qpcU/egKQCJeKDvACiI6OKRp4LWV1qWiY1tcxnu7CsAxQx7gS0NO0Ja7Jan+isElKcNxdi9hQzX9wWAUpqbgb2NK99qBwB+SnmmLwDUPJ6/dLX/ywFeazmu8GRpgk09DSAcYzva/FiT9vXI+lqVZ3t7B0S8AqSWWWLpIHc8vqQbeg5AMc1uYL+hEmwcA16NN3oOQH4KX4XXjGuB5uOucIz7egrAur85DNzaxgMxCKVjp8a4ticAFAN2qPKCZTG03BhcUN5MPID8FL7C28D6DmoDs66UciAMOJhoAP4FjgK3t7omVdcBqFVb7q1wlHQiAcyluRs43FYY1Sce2fUlN+BxPI58ECuAQsBOEd43+V3xrBuzmxcijp/YykAiAOR3caO32MjcaBjT3XSmd2+8ivc+OLCMyHIFID/OkF/lc2Cw03uWcoB035rff9053lHLuXQNoLiTQb/KLHCTlUrWWJ5NHAzT7HMOID/OkKaYRex1usT0cMbzGHYKoJBmxK9RAnZ0mYZX9emUFYAwYDolhNB9t0biCQE0qusKU81iae+EwjqSNdRlCKRi81rjOYmWOkyuAERd+ltFuVh3/CzwSwyx3BsAVHhXlRvuqPA1QK7Cx5MVNqkwjfJ9v++AF3NlHsnN82vjF7kyX7DAuMAZS4+cAjA3JoTZCi+1umTyDL8jPGgDWJMeAl7EUenAyWyZb4CC8e8nPARq5893PimFT5O+A0yN6b4fWOjYKTV/P0jVLi/ZARBqpoLr5ARXG3h1ZaKlMGq+3apV7jFYzT0WE0l2EpSIQ/mp9tI7DJgCi5eknCZBsYg34bbUBV7XFuVvaZStwAwWJbJbIWSZcASeKAbMzqUZvWziE2yYy/BY1eMrYMgyKzutBrupBaZEmA8DfgR+AgZq/zAipr3EmJSgb7kD4qjit9DwukxXfQVxewxGJG30WDm8Et0QdwBE7YytqKBxWQ1qAkPA6TGoCQwBnIYAa3wHJDEJeiS9I7TSI0q2EqwpPCfCHx3RjUiJcMxkgWxDwLfNAYbWZnMVXjW5IQw4BGxPpA4w7b6oUrGgbHSP056gqe72PAsAEfNGlytVlzpADSdjDEA9MwDgEIBhEvwtO8/Ppgau8DhtYsdtNWjgmMJJGwO7TvEn8K1BfeJwBxjQFqXUxeleMrBTcweg81NARfioixr/w46FhmcHwE4HKDO6+IZIO3FydrLMd7bzz5b5LAw4ItT/Ytfap3P8P8zHv6ZaYpBH636jAAAAAElFTkSuQmCC);\
		            background-repeat: no-repeat;\
		            background-position: center;\
		            background-size: contain;\
		            margin-bottom: 1rem;\
		        }\
		        .afirma-modal-close-button {\
		          background-color: #878787;\
		          color: #fff;\
		          flex: 1;\
		          margin-top: 0.4rem;\
		          padding: 0.5rem 1rem;\
		          border: none;\
		          border-radius: 4px;\
		          font-family: Helvetica, Arial, sans-serif;\
		          font-size: 16px;\
		          cursor: pointer;\
		          box-sizing: border-box;\
		        }\
		        .afirma-modal-action-button {\
		          background-color: #c33400;\
		          color: #fff;\
		          flex: 1;\
		          margin-top: 0.4rem;\
		          padding: 0.5rem 1rem;\
		          border: none;\
		          border-radius: 4px;\
		          font-family: Helvetica, Arial, sans-serif;\
		          font-size: 16px;\
		          cursor: pointer;\
		          box-sizing: border-box;\
		        }\
		        /* Texto del mensaje */\
		        .afirma-modal-loading-message, .afirma-modal-error-message {\
		          margin-top: 10px;\
		          font-family: Helvetica, Arial, sans-serif;\
		          font-size: 16px;\
		          color: #333;\
		        }\
				\
		        .afirma-modal-loading-message a, .afirma-modal-error-message a {\
		          color: #c33400;\
		          line-height: 1.5rem;\
		        }\
				\
		        .afirma-modal-loading-message a img, .afirma-modal-error-message a img {\
		            margin-top: 1rem;\
		            width: 140px;\
		            max-width: 140px;\
		        }\
		        /* Panel de botones: por defecto en fila (pantallas pequenas) */\
		        .afirma-modal-button-container {\
		            display: flex;\
		            flex-direction: column;\
		            justify-content: flex-end;\
		            width: 100%;\
		            margin-top: 20px;\
		            box-sizing: border-box;\
		        }\
		        /* Elimina margen derecho del ultimo boton */\
		        .afirma-modal-button-container button:last-child {\
		            margin-right: 0;\
		        }\
		        /* Spinner para indicar carga */\
		        .afirma-modal-spinner {\
		            border: 4px solid rgba(0, 0, 0, 0.1);\
		            border-top-color: #c33400;\
		            width: 24px;\
		            height: 24px;\
		            border-radius: 50%;\
		            animation: spin 1s linear infinite;\
		            margin-top: 10px;\
		        }\
		        @keyframes spin {\
		            to { transform: rotate(360deg); }\
		        }\
		    ";
		    var styleSheet = document.createElement("style");
		    styleSheet.innerText = styles;
		    document.head.appendChild(styleSheet);
		  }
		
		function checkServletsConfig(clientAddress) {
			if (storageServletAddress == null || retrieverServletAddress == null) {
				var storageServletDefaultAddress;
				var retrieverServletDefaultAddress;
				if (!!clientAddress) {
					storageServletDefaultAddress = clientAddress + "/afirma-signature-storage/StorageService";
					retrieverServletDefaultAddress = clientAddress + "/afirma-signature-retriever/RetrieveService";
				} else {
					storageServletDefaultAddress = window.location.origin + "/afirma-signature-storage/StorageService";
					retrieverServletDefaultAddress = window.location.origin + "/afirma-signature-retriever/RetrieveService";
				}
				if (Platform.isIOS() || Platform.isAndroid()) {
					checkComunicationServices(storageServletDefaultAddress, retrieverServletDefaultAddress, true);	
				} else {
					checkComunicationServices(storageServletDefaultAddress, retrieverServletDefaultAddress, false);
				}					
			} else {
				checkComunicationServices(storageServletAddress, retrieverServletAddress, false);
			}
		}

		/**
		 * Funciones de comprobacion de entorno.
		 */
		var Platform = ( function () {
			/** Indica si el sistema operativo es Android. */
			function isAndroid() {
				return navigator.userAgent.toUpperCase().indexOf("ANDROID") != -1 ||
					navigator.appVersion.toUpperCase().indexOf("ANDROID") != -1 ||
					// Para la deteccion de los Kindle Fire
					navigator.userAgent.toUpperCase().indexOf("SILK/") != -1 ||
					navigator.userAgent.toUpperCase().indexOf("KFJWI") != -1 ||
					navigator.userAgent.toUpperCase().indexOf("KFJWA") != -1 ||
					navigator.userAgent.toUpperCase().indexOf("KFTT") != -1 ||
					navigator.userAgent.toUpperCase().indexOf("KFOT") != -1 ||
					navigator.userAgent.toUpperCase().indexOf("KINDLE FIRE") != -1
					;
			}

			/** Indica si el sistema operativo es iOS. */
			function isIOS() {
				return (navigator.userAgent.toUpperCase().indexOf("IPAD") != -1) ||
				(navigator.userAgent.toUpperCase().indexOf("IPOD") != -1) ||
				(navigator.userAgent.toUpperCase().indexOf("IPHONE") != -1) ||
				 // En iOS 13, Safari tiene el mismo userAgent que el Safari de macOS,
				 // asi que lo distinguimos por los puntos de presion admitidos
				 (navigator.platform === 'MacIntel' && navigator.maxTouchPoints > 1);
			}

			/** Indica si el navegador es Internet Explorer. */
			function isInternetExplorer() {
				return !!(navigator.userAgent.match(/MSIE/))	/* Internet Explorer 10 o inferior */
				|| !!(navigator.userAgent.match(/Trident/) && navigator.userAgent.match(/rv:11/)) /* Internet Explorer 11 (Opcion 1) */
				|| !!navigator.userAgent.match(/Trident.*rv[ :]*11\./); /* Internet Explorer 11 (Opcion 2) */
			}
			
			/** Indica si el navegador es Internet Explorer 10 o inferior. */
			function isInternetExplorer10orLower() {
				return !!(navigator.userAgent.match(/MSIE/));
			}
			
			/** Indica si el navegador es Internet Explorer 7 o inferior. */
			function isInternetExplorer7orLower() {
				var myNav = navigator.userAgent.toLowerCase();
				return 7 >= (myNav.indexOf('msie') != -1) ? parseInt(myNav.split('msie')[1]) : false;
			}

			/** Determina con un boolean si se accede a la web con Safari 10. */
			function isSafari10() {
				navigator.sayswho= (function(){
				    var ua= navigator.userAgent, tem, 
				    M= ua.match(/(opera|chrome|safari|firefox|msie|trident(?=\/))\/?\s*(\d+)/i) || [];
				    if(/trident/i.test(M[1])){
				        tem=  /\brv[ :]+(\d+)/g.exec(ua) || [];
				        return 'IE '+(tem[1] || '');
				    }
				    if(M[1]=== 'Chrome'){
				        tem= ua.match(/\b(OPR|Edge)\/(\d+)/);
				        if(tem!= null) return tem.slice(1).join(' ').replace('OPR', 'Opera');
				    }
				    M= M[2]? [M[1], M[2]]: [navigator.appName, navigator.appVersion, '-?'];
				    if((tem= ua.match(/version\/(\d+)/i))!= null) M.splice(1, 1, tem[1]);
				    return M.join(' ');
				})();
				return navigator.sayswho == 'Safari 10';
			}
			
			/** Indica si el navegador es Firefox. */
			function isFirefox() {
				return navigator.userAgent.toUpperCase().indexOf("FIREFOX") != -1
			}
			
			/** Indica si el navegador es Firefox 60 o inferior. */
			function isFirefox60orLower() {
				navigator.sayswho= (function(){
				    var ua= navigator.userAgent, tem, 
				    M= ua.match(/(opera|chrome|safari|firefox|msie|trident(?=\/))\/?\s*(\d+)/i) || [];
				    if(/trident/i.test(M[1])){
				        tem=  /\brv[ :]+(\d+)/g.exec(ua) || [];
				        return 'IE '+(tem[1] || '');
				    }
				    if(M[1]=== 'Chrome'){
				        tem= ua.match(/\b(OPR|Edge)\/(\d+)/);
				        if(tem!= null) return tem.slice(1).join(' ').replace('OPR', 'Opera');
				    }
				    M= M[2]? [M[1], M[2]]: [navigator.appName, navigator.appVersion, '-?'];
				    if((tem= ua.match(/version\/(\d+)/i))!= null) M.splice(1, 1, tem[1]);
				    return M.join(' ');
				})();
				var myNav = navigator.sayswho;
				return (myNav.indexOf('Firefox') != -1) ? (60 >= parseInt(myNav.split('Firefox')[1])) : false;
			}

			/** Indica si el navegador es Chrome. */
			function isChrome() {
				return navigator.userAgent.toUpperCase().indexOf("CHROME/") != -1 ||
					navigator.userAgent.toUpperCase().indexOf("CHROMIUM") != -1;
			}
			
			/* Metodos que publicamos del objeto */
			return {
				isAndroid : isAndroid,
				isIOS : isIOS,
				isInternetExplorer : isInternetExplorer,
				isInternetExplorer10orLower : isInternetExplorer10orLower,
				isInternetExplorer7orLower : isInternetExplorer7orLower,
				isSafari10 : isSafari10,
				isFirefox : isFirefox,
				isFirefox60orLower : isFirefox60orLower,
				isChrome : isChrome				
			};
		})(window, undefined);
		
	   /**
	   * Dialogo para mostrar mensajes con posibles errores y con botones operables a nivel interno.
	   */
	  var Dialog = (function () {
	    //URLs por defecto
	    var pcDownloadURL = currentLocale.pc_download_url;
	    var androidDownloadURL = currentLocale.android_download_url;
	    var iosDownloadURL = currentLocale.ios_download_url;
	
	    //Clases por defecto
	    var backgroundClass = "afirma-modal-backdrop";
	    var dialogClass = "afirma-modal-container";
	    var messagePannelClass = "afirma-modal-message-panel";
	    var loadingTextClass = "afirma-modal-loading-message";
	    var errorTextClass = "afirma-modal-error-message";
	    var buttonContainerClass = "afirma-modal-button-container";
	    var actionButtonClass = "afirma-modal-action-button";
	    var closeButtonClass = "afirma-modal-close-button";
	    var logoClass = "afirma-modal-logo";
	    var spinnerClass = "afirma-modal-spinner";
	    var warningClass = "afirma-modal-warning";
	
	    var adminContactInfo = null;
	    var alternativeAndroidAppLink = null;
	    var alternativeIOSAppLink = null;
	
	    // Flags
	    var enabled = true;
	    var enabledLoading = true;
	    var enabledError = true;
	    var warningText =
	      "<span id='afirmaWarningText' class='" +
	      warningClass +
	      "'>" +
	      currentLocale.warning +
	      "</span> ";

	    //Setters
	    function enableSupportDialog(isEnabled) {
	      enabled = isEnabled;
	    }
	    function enableLoadingDialog(isEnabled) {
	      enabledLoading = isEnabled;
	    }
	    function enableErrorDialog(isEnabled) {
	      enabledError = isEnabled;
	    }
	
	    function setBackgroundClass(cls) {
	      backgroundClass = cls;
	    }
	    function setDialogClass(cls) {
	      dialogClass = cls;
	    }
	    function setLoadingTextClass(cls) {
	      loadingTextClass = cls;
	    }
	    function setErrorTextClass(cls) {
	      errorTextClass = cls;
	    }
	    function setMessagePannelClass(cls) {
	      messagePannelClass = cls;
	    }
	    function setButtonContainerClass(cls) {
	      buttonContainerClass = cls;
	    }
	    function setActionButtonClass(cls) {
	      actionButtonClass = cls;
	    }
	    function setCloseButtonClass(cls) {
	      closeButtonClass = cls;
	    }
	    function setLogoClass(cls) {
	      logoClass = cls;
	    }
	    function setSpinnerClass(cls) {
	      spinnerClass = cls;
	    }
	
	    function setPCDownloadURL(url) {
	      pcDownloadURL = url;
	    }
	    function setAndroidDownloadURL(url) {
	      androidDownloadURL = url;
	    }
	    function setIOSDownloadURL(url) {
	      iosDownloadURL = url;
	    }
	    function setAdminContactInfo(text) {
	      adminContactInfo = text;
	    }
	    function setAlternativeAndroidAppLink(text) {
	      alternativeAndroidAppLink = text;
	    }
	    function setAlternativeIOSAppLink(text) {
	      alternativeIOSAppLink = text;
	    }
	
	    function setWarningClass(customClass) {
	      warningClass = customClass;
	      warningText =
	        "<span id='afirmaWarningText' class='" +
	        warningClass +
	        "'>" +
	        currentLocale.warning +
	        "</span> ";
	    }
	
	    function isEnabled() {
	      return enabled && !Platform.isInternetExplorer();
	    }
	
	    function showLoadingDialog() {
	      showSupportDialog(currentLocale.loading);
	    }
	
	    function showErrorDialog(
	      errorType,
	      actionButtonCallback,
	      closeButtonCallback
	    ) {
	      var messageError;
	      var actionButtonText = null;
	      var closeButtonText = currentLocale.close;
	      switch (errorType) {
	        case ERROR_CONNECTING_AFIRMA:
	          messageError = Dialog.buildErrorConnectingApplicationMsg();
	          actionButtonText = currentLocale.retry_operation;
	          break;
	        case ERROR_NO_COMPATIBLE_PROCEDURE:
	          messageError = Dialog.buildCustomNoCompatibleProcedure();
	          break;
	        case ERROR_CONNECTING_SERVICE:
	          messageError = Dialog.buildCustomErrorServerMsg();
	          if (!!isCompatibleProcedure) {
	            actionButtonText = currentLocale.retry_operation;
	          }
	          break;
	        case ERROR_CHECKING_SERVICE:
	          var adminMsg = "";
	          if (adminContactInfo != null) {
	            adminMsg =
	              " " + currentLocale.contact_admin + " " + adminContactInfo;
	          }
	          messageError = currentLocale.error_connecting_service + adminMsg;
	          break;
	      }
	      var enabled = showSupportDialog(
	        messageError,
	        actionButtonText,
	        actionButtonCallback,
	        closeButtonText,
	        closeButtonCallback
	      );
	      return enabled;
	    }
	
		function showWarningDialog(
	      warningType,
	      closeButtonCallback
	    ) {
	      var messageWarning;
	      var closeButtonText;
	      switch (warningType) {
	        case WARNING_INSECURE_CONTEXT:
	          messageWarning = buildUnsecureContextWarningMsg();
	          closeButtonText = currentLocale.ok;
	          break;
	      }
	      var enabled = showSupportDialog(
	        messageWarning,
			null,
			null,
	        closeButtonText,
	        closeButtonCallback
	      );
	      return enabled;
	    }
		
	    /**
	     * Muestra un diálogo de soporte responsivo.
	     * Siempre se utiliza un div con backdrop que bloquea todo el scroll (body y html).
	     * El modal se centra y adapta a cambios de tamaño.
	     * Cierra el modal si se pulsa la tecla Esc.
	     * Parámetros:
	     *   - messageType: contenido HTML del mensaje a mostrar (puede incluir spinner).
	     *   - actionButtonText: texto del botón de acción (opcional).
	     *   - actionButtonCallback: callback al hacer clic en botón de acción (opcional).
	     *   - closeButtonText: texto del botón de cierre (opcional).
	     *   - closeButtonCallback: callback al cerrar el diálogo (opcional).
	     */
	    function showSupportDialog(
	      messageType,
	      actionButtonText,
	      actionButtonCallback,
	      closeButtonText,
	      closeButtonCallback
	    ) {
	      if (!Dialog.isEnabled()) return false;
	      disposeSupportDialog();
	
	      // Backdrop that blocks and centers
	      var parentDiv = document.createElement("div");
	      parentDiv.setAttribute("id", "afirmaSupportDialog");
	      parentDiv.setAttribute("class", backgroundClass);
	
	      // Main modal container
	      var childDiv = document.createElement("div");
	      childDiv.setAttribute("id", "afirmaChildDiv");
	      childDiv.setAttribute("class", dialogClass);
	      // Accessibility: identify as modal dialog
	      childDiv.setAttribute("role", "dialog");
	      childDiv.setAttribute("aria-modal", "true");
	      // Use aria-label instead of aria-labelledby to avoid duplicate reading
	      childDiv.setAttribute("aria-label", "Autofirma");
	
	      // Content panel: logo + message
	      var messagePanel = document.createElement("div");
	      messagePanel.setAttribute("id", "afirmaMessagePanel");
	      messagePanel.setAttribute("class", messagePannelClass);
	
	      var imgDiv = document.createElement("div");
	      imgDiv.setAttribute("id", "afirmaImgDiv");
	      imgDiv.setAttribute("class", logoClass);
	
	      var isLoadingDialog = true;
	
	      if (actionButtonText != null || closeButtonText != null) {
	        isLoadingDialog = false;
	      }
	
	      var messageDiv = document.createElement("div");
	      var spanSupportMessage = document.createElement("span");
	      if (isLoadingDialog) {
	        spanSupportMessage.setAttribute("class", loadingTextClass);
	      } else {
	        spanSupportMessage.setAttribute("class", errorTextClass);
	      }
	      spanSupportMessage.setAttribute("id", "afirmaSupportDialogLabel");
	      spanSupportMessage.innerHTML = messageType;
	
	      messageDiv.appendChild(spanSupportMessage);
	      messagePanel.appendChild(imgDiv);
	      messagePanel.appendChild(messageDiv);
	
	      // Buttons panel
	      var buttonsPanel = document.createElement("div");
	      buttonsPanel.setAttribute("class", buttonContainerClass);
	
	      if (actionButtonText != null) {
	        var actionButton = document.createElement("button");
	        actionButton.setAttribute("id", "afirmaActionButton");
	        actionButton.setAttribute("class", actionButtonClass);
	        actionButton.textContent = actionButtonText;
	        actionButton.addEventListener("click", function () {
	          disposeSupportDialog();
			  if (actionButtonCallback) actionButtonCallback();
	        });
	        buttonsPanel.appendChild(actionButton);
	        isLoadingDialog = false;
	      }
	
	      if (closeButtonText != null) {
	        var closeButton = document.createElement("button");
	        closeButton.setAttribute("id", "afirmaCloseButton");
	        closeButton.setAttribute("class", closeButtonClass);
	        closeButton.textContent = closeButtonText;
	        closeButton.addEventListener("click", function () {
	          disposeSupportDialog();
	          if (closeButtonCallback) closeButtonCallback();
	        });
	        buttonsPanel.appendChild(closeButton);
	        isLoadingDialog = false;
	      }
	
	      if (isLoadingDialog) {
	        if (!enabledLoading) return false;
	        var spinner = document.createElement("div");
	        spinner.setAttribute("class", spinnerClass);
	        messagePanel.appendChild(spinner);
	      } else {
	        if (!enabledError) return false;
	      }
	
	      childDiv.appendChild(messagePanel);
	      if (!isLoadingDialog) childDiv.appendChild(buttonsPanel);
	
	      // (Se elimina aria-labelledby/aria-describedby para evitar duplicados)
	
	      parentDiv.appendChild(childDiv);
	      document.body.appendChild(parentDiv);
	
	      // Hide background from screen readers
	      Array.from(document.body.children).forEach(function (el) {
	        if (el !== parentDiv) {
	          el.setAttribute("aria-hidden", "true");
	        }
	      });
	
	      // Prevent page scrolling
	      document.body.style.overflow = "hidden";
	      document.documentElement.style.overflow = "hidden";
	
	      // Manage focus
	      var previousActive = document.activeElement;
	      parentDiv._previousActive = previousActive;
	      childDiv.setAttribute("tabindex", "-1");
	      childDiv.focus();
	
	      // Close on Escape and restore focus
	      var escListener = function (event) {
	        if (event.key === "Escape") {
	          disposeSupportDialog();
	          if (closeButtonCallback) closeButtonCallback();
	        }
	      };
	      document.addEventListener("keydown", escListener);
	      parentDiv._escListener = escListener;
	
	      return true;
	    }
	
	    /**
	     * Cierra y elimina el diálogo de soporte abierto y restaura el scroll.
	     * Elimina también el listener de tecla Esc.
	     */
	    function disposeSupportDialog() {
	      // Obtén el overlay
	      var overlay = document.getElementById("afirmaSupportDialog");
	      if (!overlay) return;
	
	      // Restaurar la visibilidad del screen reader
	      Array.from(document.body.children).forEach(function (el) {
	        if (el !== overlay) {
	          el.removeAttribute("aria-hidden");
	        }
	      });
	
	      // Restaurar Scroll
	      document.body.style.overflow = "";
	      document.documentElement.style.overflow = "";
	
	      // Restaurar Focus
	      var previousActive = overlay._previousActive;
	      if (previousActive && typeof previousActive.focus === "function") {
	        previousActive.focus();
	      }
	
	      // Limpiar el event listener
	      document.removeEventListener("keydown", overlay._escListener);
	
	      // Eliminar el overlay
	      overlay.remove();
	    }
	
	    /* Construye el mensaje que debe mostrarse en un error de conexion con la aplicacion */
	    function buildErrorConnectingApplicationMsg() {
	      if (Platform.isAndroid() || Platform.isIOS()) {
	        return (
	          currentLocale.error_connecting_client +
	          "<br>" +
	          Dialog.buildCustomUrl()
	        );
	      } else {
	        return (
	          currentLocale.error_connecting_autofirma +
	          "<br>" +
	          Dialog.buildCustomUrl()
	        );
	      }
	    }
	
	    /** Construye el enlace que se necesite segun el SO con el que se opere. */
	    function buildCustomUrl() {
	      var autoFirmaLink;
	      if (Platform.isAndroid()) {
	        autoFirmaLink = androidDownloadURL;
	        autoFirmaLink += "<br>" + currentLocale.install_client;
	      } else if (Platform.isIOS()) {
	        autoFirmaLink = iosDownloadURL;
	        autoFirmaLink += "<br>" + currentLocale.install_client;
	      } else {
	        autoFirmaLink = pcDownloadURL;
	        autoFirmaLink += "<br>" + currentLocale.restore_installation;
	        if (Platform.isFirefox()) {
	          autoFirmaLink +=
	            "<br>" + warningText + currentLocale.firefox_reinstall_message;
	        }
	      }
	      return autoFirmaLink;
	    }
	
	    /** Construye el mensaje para tramites incompatibles que se necesite segun el SO con el que se opere. */
	    function buildCustomNoCompatibleProcedure() {
	      var noCompatibleMsg = currentLocale.no_compatible_procedure;
	      if (Platform.isAndroid() && alternativeAndroidAppLink != null) {
	        noCompatibleMsg +=
	          currentLocale.procedure_from_url + " " + alternativeAndroidAppLink;
	      } else if (Platform.isIOS() && alternativeIOSAppLink != null) {
	        noCompatibleMsg +=
	          currentLocale.procedure_from_url + " " + alternativeIOSAppLink;
	      } else {
	        noCompatibleMsg += currentLocale.access_from_pc;
	      }
	      return noCompatibleMsg;
	    }
	
	    /** Construye el mensaje para errores relacionados con la conexion del servidor. */
	    function buildCustomErrorServerMsg() {
	      var errorMsg = currentLocale.error_connecting_server_recovering;
	      if (!isCompatibleProcedure) {
	        errorMsg = buildCustomNoCompatibleProcedure();
	      } else if (isErrorCheckingServices && !!adminContactInfo) {
	        errorMsg += " " + currentLocale.contact_admin + " " + adminContactInfo;
	      }
	      return errorMsg;
	    }
	
		function buildUnsecureContextWarningMsg() {
			return warningText + currentLocale.unsecure_context;
		}
		
	    return {
	      buildErrorConnectingApplicationMsg: buildErrorConnectingApplicationMsg,
	      buildCustomUrl: buildCustomUrl,
	      buildCustomNoCompatibleProcedure: buildCustomNoCompatibleProcedure,
	      buildCustomErrorServerMsg: buildCustomErrorServerMsg,
	      enableSupportDialog: enableSupportDialog,
	      enableLoadingDialog: enableLoadingDialog,
	      enableErrorDialog: enableErrorDialog,
	      setBackgroundClass: setBackgroundClass,
	      setDialogClass: setDialogClass,
	      setLoadingTextClass: setLoadingTextClass,
	      setErrorTextClass: setErrorTextClass,
	      setWarningClass: setWarningClass,
	      setMessagePannelClass: setMessagePannelClass,
	      setButtonContainerClass: setButtonContainerClass,
	      setActionButtonClass: setActionButtonClass,
	      setCloseButtonClass: setCloseButtonClass,
	      setLogoClass: setLogoClass,
	      setSpinnerClass: setSpinnerClass,
	      isEnabled: isEnabled,
	      setAlternativeAndroidAppLink: setAlternativeAndroidAppLink,
	      setAlternativeIOSAppLink: setAlternativeIOSAppLink,
	      setPCDownloadURL: setPCDownloadURL,
	      setAndroidDownloadURL: setAndroidDownloadURL,
	      setIOSDownloadURL: setIOSDownloadURL,
	      setAdminContactInfo: setAdminContactInfo,
	      showLoadingDialog: showLoadingDialog,
	      showErrorDialog: showErrorDialog,
		  showWarningDialog: showWarningDialog,
	      disposeSupportDialog: disposeSupportDialog,
	    };
	  })();
	  
		/* Con esta variable se da visibilidad solo a los metodos que podran utilizar los integradores */
		SupportDialog = (function () {
		    return {
		      enableSupportDialog: Dialog.enableSupportDialog,
		      enableLoadingDialog: Dialog.enableLoadingDialog,
		      enableErrorDialog: Dialog.enableErrorDialog,
		      setLoadingTextClass: Dialog.setLoadingTextClass,
		      setPCDownloadURL: Dialog.setPCDownloadURL,
		      setBackgroundClass: Dialog.setBackgroundClass,
		      setDialogClass: Dialog.setDialogClass,
		      setLoadingTextClass: Dialog.setLoadingTextClass,
		      setErrorTextClass: Dialog.setErrorTextClass,
		      setWarningClass: Dialog.setWarningClass,
		      setMessagePannelClass: Dialog.setMessagePannelClass,
		      setButtonContainerClass: Dialog.setButtonContainerClass,
		      setActionButtonClass: Dialog.setActionButtonClass,
		      setCloseButtonClass: Dialog.setCloseButtonClass,
		      setLogoClass: Dialog.setLogoClass,
		      setSpinnerClass: Dialog.setSpinnerClass,
		      setPCDownloadURL: Dialog.setPCDownloadURL,
		      setAndroidDownloadURL: Dialog.setAndroidDownloadURL,
		      setIOSDownloadURL: Dialog.setIOSDownloadURL,
		      setAdminContactInfo: Dialog.setAdminContactInfo,
		      setAlternativeAndroidAppLink: Dialog.setAlternativeAndroidAppLink,
		      setAlternativeIOSAppLink: Dialog.setAlternativeIOSAppLink,
		    };
  		})();
		
		/**
		 * Funciones de utilidad.
		 */
		var AfirmaUtils = ( function (window, undefined) {
				
				/* Mayor entero. */
				var MAX_NUMBER = 2147483648;

				/* Caracteres validos para los ID de sesion */
				var VALID_CHARS_TO_ID = "1234567890abcdefghijklmnopqrstuwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ";

				/* Numero de puerto minimo seleccionable. */
				var MIN_PORT = 1024;
				
				/* Puerto minimo del rango de puertos aleatorios. */
				var DEFAULT_MIN_PORT = 49152;
				
				/* Numero de puerto maximo seleccionable. */
				var MAX_PORT = 65535;
				
				/** Genera un nuevo identificador de sesion aleatorio. */
				function generateNewIdSession () {
					var ID_LENGTH = 20;
					var random = "";
					var randomInts;
					if (typeof window.crypto != "undefined" && typeof window.crypto.getRandomValues != "undefined") {
						randomInts = new Uint32Array(ID_LENGTH);
						window.crypto.getRandomValues(randomInts);
					}
					else {
						randomInts = new Array(ID_LENGTH);
						for (var i = 0; i < ID_LENGTH; i++) {
							randomInts[i] = getRandom();
						}
					}

					for (var i = 0; i < ID_LENGTH; i++) {
						random += VALID_CHARS_TO_ID.charAt(Math.floor(randomInts[i] % VALID_CHARS_TO_ID.length));
					}

					return random;
				}
				
				function getRandom() {
					return rnd() * MAX_NUMBER;
				}

				/** Genera numeros aleatorios con una distribucion homogenea. */
				var seed;
				function rnd () {
					if (seed == undefined) {
						seed = new Date().getMilliseconds() * 1000 * Math.random();
					}
				    seed = (seed * 9301 + 49297) % 233280;
				    return seed / 233280;
				}
				
				/**
				 * Obtiene 3 puertos aleatorios dentro del rango indicado, sin salirse del rango valido.
				 * Si no se indican limites, se consideraran el rango minimo y el maximo de puertos aleatorios.
				 * Si se indica un rango de 
				 */
				function getRandomPorts (port1, port2) {
					
					// Definimos el rango de aleatorios. Si no se define el puerto minimo,
					// tomaremos el minimo del ranfo de puertos aleatorios. Si se definen
					// minimo y/o maximo, deberan estar dentro del rango valido
					var minPort = !!port1 ? Math.max(port1, MIN_PORT) : DEFAULT_MIN_PORT;
					var maxPort = !!port2 ? Math.min(port2, MAX_PORT) : MAX_PORT;

					// Obtenemos 3 aleatorios unicos de ese rango, menos si el rango es menor 
					var ports = new Array();
					switch (maxPort - minPort) {
					case 0:
						ports[0] = minPort;
						break;
					case 1:
						ports[0] = getUniqueRandom(minPort, maxPort, ports);
						ports[1] = getUniqueRandom(minPort, maxPort, ports);
						break;
					default:
						ports[0] = getUniqueRandom(minPort, maxPort, ports);
						ports[1] = getUniqueRandom(minPort, maxPort, ports);
						ports[2] = getUniqueRandom(minPort, maxPort, ports);
					}
					return ports;
				}
				
				/**
				 * Obtiene aleatoriamente un entero de entre un rango indicado
				 * teniendo en cuenta de que no puede ser  un numero aleatorio
				 */
				function getUniqueRandom(startLimit, endLimit, currentRandoms) {
					
					// Si no hay mas aleatorios en el rango, devolvemos un
					// valor para evitar el bucle infinito
					if (currentRandoms.length > endLimit - startLimit) {
						return 0; 
					}
					
					var contained;
					do {
						var rand = Math.floor((Math.random() * (endLimit + 1 - startLimit))) + startLimit;
						contained = isContained(rand, currentRandoms);
					} while (contained);
					
					return rand;
				}
				
				/**
				 * Comprueba si un valor es uno de los valores contenidos en un array.
				 */
				function isContained(value, ar) {
					for (var i = 0; i < ar.length; i++) {
						if (ar[i] === value) {
							return true;
						}
					}
					return false;
				}
				
				/**
				 * Decodifica y parsea los datos como JSON. Si no eran un JSON,
				 * devuelve una excepcion.
				 */
				function parseJSONData(dataB64) {
					var dataDecoded = Base64.decode(dataB64);
					return JSON.parse(dataDecoded);
				}
				
				/** Comprueba que no haya identificadores repetidos */
				function checkExistingId(singleSigns, newId){
					
					for (var i = 0 ; i < singleSigns.length ; i++) {
						if (singleSigns[i].id == newId){
							throw new Error("El id de la firma a agregar = \"" + singleSigns[i].id + "\" ya existe en el lote");
						}
					}
				}
				
				/* Metodos que publicamos del objeto */
				return {
					/** Genera un nuevo identificador de sesion aleatorio. */
					generateNewIdSession : generateNewIdSession,
					getRandomPorts : getRandomPorts,
					parseJSONData : parseJSONData,
					checkExistingId : checkExistingId,
					getRandom : getRandom
				};
		})(window, undefined);

		/**
		 * Cliente para la conexi&oacute;n con Autofirma a traves de Secure WebSockets.
		 */
		var AppAfirmaWebSocketClient = ( function (window, undefined) {
			
			var PROTOCOL_VERSION = 4;
			
			var SERVER_HOST = "127.0.0.1";

			var URL_REQUEST_PREFIX = "wss://" + SERVER_HOST + ":";
			
			var OPERATION_LOAD = "load";
			
			var OPERATION_MULTI_LOAD = "multiload";
			
			var OPERATION_WITHOUT_RETURN = "save";
			
			var OPERATION_BATCH = "batch";
			
			var OPERATION_SELECT_CERTIFICATE = "certificate";

			var OPERATION_SIGN = "sign";
			
			// Tiempo de espera entre los intentos de conexion para obtener el resultado de la operacion por websocket
			var AUTOFIRMA_GETRESULT_TIME = 2000;

			/** Informacion de error. */
			var errorMessage = '';
			var errorType = '';
			var errorCode = '';
		
			
			/** WebSocket para la comunicacion con la aplicacion. Antes de crearlo
			 * (new WebSocket(urlRequest)) es necesario arrancar la aplicacion.  */
			var ws = "";
			
			/** Referencias que se usaran temporalmente mientras se trata de abrir el Websocket. */			
			var websocketsClients = new Array();
			
			/** Operacion que se manda a ejecutar. */
			var currentOperation = "";
			
			/** URL de la peticion enviada. */
			var currentOperationUrl = "";
						
			/** Indica si se ha establecido la conexion o no */
			var connected = false;

			/** Versiones para descartar eventos y reintentos de operaciones obsoletas. */
			var connectionVersion = 0;
			var operationVersion = 0;

			/** Id de la sesion establecida. */
			var idSession = AfirmaUtils.generateNewIdSession();
			
			/** Almacen de claves cargado por defecto */
			var defaultKeyStore = null;

			/** Funcion callback que se lanza al obtener un resultado */ 
			var successCallback = null;
			
			/** Funcion error callback */
			var errorCallback = null;
			
			/** Limite inferior del rango donde buscar el puerto a abrir. */ 
			var minPort = null;
			
			/** Limite superior del rango donde buscar el puerto a abrir. */ 
			var maxPort = null;
						
			/**
			 * Establece el rango del que se obtendran los puertos aleatorios.
			 * Si solo se indica un valor, siempre se usara ese puerto.
			 */
			var setPortRange = function (minRangeLimit,  maxRangeLimit) {
				minPort = minRangeLimit;
				maxPort = maxRangeLimit;
			}
			
			/** Establece el almacen de certificados de que se debe utilizar por defecto. */
			var setKeyStore = function (keystore) {
				defaultKeyStore = keystore;
			};
			
			/**
			 * Inicia el proceso de seleccion de certificado.
			 */
			var selectCertificate = function (extraParams, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_SELECT_CERTIFICATE;
				var requestData = createSelectCertificateRequest(extraParams);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			};
			
			/**
			 * Inicia el proceso de firma electronica.
			 */
			var sign = function (dataB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				signOperation("sign", dataB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction);
			};

			/**
			 * Inicia el proceso de cofirma de una firma electr&oacute;nica. 
			 */
			var coSign = function (signB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				signOperation("cosign", signB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction);
			};

			/**
			 * Inicia el proceso de contrafirma de una firma electr&oacute;nica.
			 */
			var counterSign = function (signB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				signOperation("countersign", signB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction);
			};

			/**
			 * Realiza una operacion de firma/multifirma comunicandose con la aplicacion nativa por socket.
			 * @param signId Identificador de la operacion a realizar (sign, cosign y countersign).
			 * @param dataB64 Datos o firma en base 64.
			 * @param algorithm Algoritmo de firma.
			 * @param format Formato de firma.
			 * @param extraParams Par&aacute;metros para la configuraci&oacute;n de la operaci&oacute;n.
			 */
			function signOperation (signId, dataB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_SIGN;
				var requestData = createSignRequest(signId, algorithm, format, extraParams,
						normalizeBase64Data(dataB64));
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			}

			/**
			 * Inicia el proceso de firma por lotes.
			 */
			var signAndSaveToFile = function (opId, dataB64, algorithm, format, extraParams, outputFileName, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_SIGN;
				var requestData = createSignAndSaveRequest(opId, normalizeBase64Data(dataB64),
						algorithm, format, extraParams, outputFileName);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			};

			/**
			 * Inicia el proceso de firma por lotes.
			 */
			var signBatchXML = function (batchB64, batchPreSignerUrl, batchPostSignerUrl, extraParams, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_BATCH;
				var requestData = createBatchRequest(batchPreSignerUrl, batchPostSignerUrl,
						extraParams, normalizeBase64Data(batchB64), false);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			};
			
			/**
			 * Inicia el proceso de firma por lotes con JSON
			 */
			var signBatchJSON = function (jsonRequestB64, batchPreSignerUrl, batchPostSignerUrl, certFilters, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_BATCH;
				var requestData = createBatchRequest(batchPreSignerUrl, batchPostSignerUrl,
						certFilters, jsonRequestB64, true);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			};

			/**
			 * Inicia el proceso de carga de un fichero.
			 * @param title Titulo de la ventana de dialogo
			 * @param extensions Extensiones permitidas
			 * @param description Descripcion del tipo de archivo a cargar
			 * @param filePath Ruta del archivo por defecto
			 * @param successCallbackFunction Funcion de callback tras exito
			 * @param errorCallbackFunction Funcion de callback tras error
			 */
			var getFileNameContentBase64 = function (title, extensions, description, filePath, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_LOAD;
				var requestData = createLoadDataRequest("load", title, extensions, description, filePath, false);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			}

			/**
			 * Inicia el proceso de carga de uno o varios ficheros.
			 * @param title Titulo de la ventana de dialogo
			 * @param extensions Extensiones permitidas
			 * @param description Descripcion del tipo de archivo a cargar
			 * @param filePath Ruta del archivo por defecto
			 * @param successCallbackFunction Funcion de callback tras exito
			 * @param errorCallbackFunction Funcion de callback tras error
			 */
			var getMultiFileNameContentBase64 = function (title, extensions, description, filePath, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_MULTI_LOAD;
				var requestData = createLoadDataRequest("load", title, extensions, description, filePath, true);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			}
			
			/**
			 * Inicia el proceso de guardado de datos en disco.
			 */
			var saveDataToFile = function (dataB64, title, filename, extension, description, successCallbackFunction, errorCallbackFunction) {
				currentOperation = OPERATION_WITHOUT_RETURN;
				var requestData = createSaveDataRequest(normalizeBase64Data(dataB64), title, filename, extension, description);
				execAppIntent(buildUrl(requestData), successCallbackFunction, errorCallbackFunction);
			}
			
			/** Establece las funciones callback que gestionan el resultado de una operacion. */
			function setCallbacks(successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
			}
			
			/** Convierte un base64 estandar en base64 URL SAFE. */
			function normalizeBase64Data(dataB64) {
				return !!dataB64 ? dataB64.replace(/\+/g, "-").replace(/\//g, "_") : null;
			}
			
			/** Crea una peticion de seleccion de certificado. */
			function createSelectCertificateRequest(extraParams) {
				var data = new Object();
				data.op = createKeyValuePair ("op", "selectcert");
				data.idsession = createKeyValuePair ("idsession", idSession);
				data.properties = createKeyValuePair ("properties", extraParams != null ? Base64.encode(extraParams, true) : null, true);
				data.ksb64 = createKeyValuePair ("ksb64", defaultKeyStore != null ? Base64.encode(defaultKeyStore, true) : null, true);
				data.sticky = createKeyValuePair ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = createKeyValuePair ("resetsticky", resetStickySignatory);
				}
				
				return data;
			}

			/** Crea una peticion de firma/multifirma. */
			function createSignRequest(signId, algorithm, format, extraParams, dataB64) {
				var data = new Object();
				data.op = createKeyValuePair("op", signId);
				data.idsession = createKeyValuePair ("idsession", idSession);
				data.algorithm = createKeyValuePair ("algorithm", algorithm);
				data.format = createKeyValuePair ("format", format); 
				data.properties = createKeyValuePair ("properties", extraParams != null ? Base64.encode(extraParams, true) : null, true);
				data.ksb64 = createKeyValuePair ("ksb64", defaultKeyStore != null ? Base64.encode(defaultKeyStore, true) : null, true);
				data.sticky = createKeyValuePair ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = createKeyValuePair ("resetsticky", resetStickySignatory);
				}
				data.appname = createKeyValuePair ("appname", !appName ? appName : DOMAIN_NAME);
				data.dat = createKeyValuePair ("dat", dataB64 == "" ? null : dataB64, true);
				if (serviceTimeout != null && serviceTimeout >= 0) {
					data.servicetimeout = createKeyValuePair ("servicetimeout", serviceTimeout, true);
				}
				
				return data;
			}

			/**
			 * Realiza una operacion de firma/multifirma seguida del guardado del resultado comunicandose
			 * con la aplicacion nativa por socket.
			 * @param signId Identificador de la operacion a realizar (sign, cosign y countersign).
			 * @param dataB64 Datos o firma en base 64.
			 * @param algorithm Algoritmo de firma.
			 * @param format Formato de firma.
			 * @param extraParams Parametros para la configuraci&oacute;n de la operaci&oacute;n.
			 */
			function createSignAndSaveRequest (signId, dataB64, algorithm, format, extraParams, outputFileName) {

				var data = new Object();
				data.op = createKeyValuePair("op", "signandsave");
				data.idsession = createKeyValuePair ("idsession", idSession);
				data.cryptoOp = createKeyValuePair("cop", signId);
				data.algorithm = createKeyValuePair ("algorithm", algorithm);
				data.format = createKeyValuePair ("format", format);
				data.properties = createKeyValuePair ("properties", !!extraParams ? Base64.encode(extraParams, true) : null, true);
				data.filename = createKeyValuePair ("filename", outputFileName);
				data.ksb64 = createKeyValuePair ("ksb64", !!defaultKeyStore ? Base64.encode(defaultKeyStore, true) : null, true);
				data.sticky = createKeyValuePair ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = createKeyValuePair ("resetsticky", resetStickySignatory);
				}
				data.appname = createKeyValuePair ("appname", !appName ? appName : DOMAIN_NAME);
				data.dat = createKeyValuePair ("dat", dataB64 == "" ? null : dataB64, true);
				if (serviceTimeout != null && serviceTimeout >= 0) {
					data.servicetimeout = createKeyValuePair ("servicetimeout", serviceTimeout, true);
				}
				
				return data;
			}

			/**
			 * Genera el objeto con los datos de la transaccion para la firma
			 */
			function createBatchRequest(batchPreSignerUrl, batchPostSignerUrl, certFilters, batchB64, isJson) {
				var data = new Object();
				data.op = createKeyValuePair("op","batch");
				data.idsession = createKeyValuePair ("idsession", idSession);
				data.batchpresignerurl = createKeyValuePair("batchpresignerurl", batchPreSignerUrl);
				data.batchpostsignerurl = createKeyValuePair("batchpostsignerurl", batchPostSignerUrl);
				data.properties = createKeyValuePair ("properties", certFilters != null ? Base64.encode(certFilters, true) : null, true);
				data.ksb64 = createKeyValuePair ("ksb64", defaultKeyStore != null ? Base64.encode(defaultKeyStore, true) : null, true);
				data.sticky = createKeyValuePair ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = createKeyValuePair ("resetsticky", resetStickySignatory);
				}
				data.appname = createKeyValuePair ("appname", !appName ? appName : DOMAIN_NAME);
				data.needcert = createKeyValuePair ("needcert", true);
				data.dat = createKeyValuePair ("dat",  batchB64 == "" ? null : batchB64, true);
				if (isJson){
					data.jsonbatch = createKeyValuePair ("jsonbatch", true);	
					if (localBatchProcess) {
						data.localBatchProcess = createKeyValuePair ("localBatchProcess", true);
					}
				}
				if (serviceTimeout != null && serviceTimeout >= 0) {
					data.servicetimeout = createKeyValuePair ("servicetimeout", serviceTimeout, true);
				}
				
				return data;
			}
			
			/**
			 * Genera el objeto con los datos de la transaccion para la operacion de carga/multicarga
			 */
			function createLoadDataRequest(loadId, title, extensions, description, filePath, multiload) {
				var data = new Object();
				data.op = createKeyValuePair("op", loadId);
				data.idsession = createKeyValuePair ("idsession", idSession);
				data.title = createKeyValuePair("title", title);
				data.extensions = createKeyValuePair("exts", extensions);
				data.description = createKeyValuePair("desc", description);
				data.filePath = createKeyValuePair("filePath", filePath);
				data.multiload = createKeyValuePair("multiload", multiload);
				
				return data;
			}
			
			/**
			 * Genera el objeto de datos para la operacion de guardar
			 */
			function createSaveDataRequest(dataB64, title, filename, extension, description) {
				var data = new Object();
				data.op = createKeyValuePair ("op", "save");
				data.idsession = createKeyValuePair ("idsession", idSession);
				data.title = createKeyValuePair ("title", title);
				data.filename = createKeyValuePair ("filename", filename);
				data.extension = createKeyValuePair ("exts", extension);
				data.description = createKeyValuePair ("desc", description);
				data.dat = createKeyValuePair ("dat",  dataB64 == "" ? null : dataB64, true);
				
				return data;
			}

			/** Construye una URL que configura la operacion a realizar. */
			function buildUrl (paramsObject) {

				// Array con los parametros de llamada
				var params = [];
				
				// Si se establecio una version minima del cliente de firma, se notifica
				if (minimumClientVersion) {
					params.push(createKeyValuePair("mcv", minimumClientVersion));
				}
				
				// Convertimos el objeto con los parametros en un array del tipo key value
				for (var x in paramsObject){
				  params.push(paramsObject[x]);
				}

				// Las URL seran del estilo "afirma://" + Id del tipo de operacion
				var intentURL = 'afirma://' + encodeURIComponent(paramsObject.op.value) + '?';
				for (var i = 0; i < params.length; i++) {
					if (params[i].value != null && params[i].value != "null") {
						intentURL += (i != 0 ? '&' : '') + params[i].key + '=' +
							(params[i].avoidEncoding === true ?
									params[i].value :
									encodeURIComponent(params[i].value));
					}
				}
				return intentURL;
			}
			
			/** Envia una peticion a la aplicacion de firma. Si no la encuentra abierta, la arranca. */
			execAppIntent = function (url, successCB, errorCB) {
				
				var currentOperationVersion = ++operationVersion;
				setCallbacks(successCB, errorCB);
				
				// Almacenamos la URL en una propiedad global que se mantendra siempre actualizada
				// porque al invocar muchas peticiones consecutivas, en caso de introducir un
				// retardo con setTimeout, queremos que las peticiones se realicen siempre para la
				// ultima operacion establecida y no la que hubiese antes de empezar la espera (lo
				// que ocurriria si le pasasemos la URL como parametro).
				currentOperationUrl = url;
				
				// Si la aplicacion no esta abierta (primera ejecucion o se ejecuta despues del
				// cierre de la aplicacion) es necesario abrirla y esperar a que este lista
				if (!isAppOpened()) {
					discardPendingWebSockets();
					// Definimos los puertos en los que intentar la conexion
					var ports = AfirmaUtils.getRandomPorts(minPort, maxPort);
					try {
						// Invocamos a la aplicacion cliente
						openNativeApp(ports);
						// Intentamos conectar con la app despues de esperar un tiempo prudencial
						console.log("Tratamos de conectar con el cliente a traves de WebSockets en los puertos " + ports);
						setTimeout(waitAppAndProcessRequest, 3000, ports, AutoScript.AUTOFIRMA_CONNECTION_RETRIES, url, successCB, errorCB, currentOperationVersion, connectionVersion);
					} catch (e) {
						errorCode = ErrorCode.Request.WEBSOCKET_INVOICE_APP.code;
						var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA, 
																		function (){execAppIntent(url, successCB, errorCB)} , 
																		function (){errorCB("java.lang.IOException", ErrorCode.Request.WEBSOCKET_INVOICE_APP.message, errorCode); });
						if(!enabled) {
							errorCB("java.lang.IOException", ErrorCode.Request.WEBSOCKET_INVOICE_APP.message, errorCode);
						}
					}
				}
				// Si la aplicacion esta abierta, se envia de inmediato la peticion
				else {
					console.log("Enviamos el mensaje al socket abierto");
					processRequest(AutoScript.AUTOFIRMA_CONNECTION_RETRIES, currentOperationVersion, connectionVersion);
				}
			}

			/** Indica si se sabe que la aplicacion esta abierta y lista para recibir peticiones. */
			function isAppOpened() {
				return !!ws && connected;
			}

			function discardPendingWebSockets() {
				for (var i = 0; i < websocketsClients.length; i++) {
					if (websocketsClients[i] !== ws) {
						detachWebSocket(websocketsClients[i]);
					}
				}
				websocketsClients.length = 0;
			}

			function detachWebSocket(webSocket) {
				if (webSocket) {
					webSocket.onopen = null;
					webSocket.onclose = null;
					webSocket.onmessage = null;
					webSocket.onerror = null;
				}
			}

			function invalidateConnection() {
				connectionVersion++;
				operationVersion++;
				var previousWebSocket = ws;
				ws = null;
				connected = false;
				currentOperationUrl = "";
				setCallbacks(null, null);
				detachWebSocket(previousWebSocket);
				discardPendingWebSockets();
				Dialog.disposeSupportDialog();
			}

			if (window.addEventListener) {
				window.addEventListener("pagehide", function(evt) {
					if (evt.persisted) {
						invalidateConnection();
					}
				});
				window.addEventListener("pageshow", function(evt) {
					if (evt.persisted) {
						invalidateConnection();
					}
				});
			}
		
			/** Abre la aplicacion para que empiece a escuchar en el puerto por defecto. */
			function openNativeApp (ports) {

				// Mostramos el dialogo de carga
				Dialog.showLoadingDialog();

				// Construimos el parametro de puertos
				var portsLine = "";
				for (var i = 0; i < ports.length; i++) {
					portsLine += ports[i];
					if (i < (ports.length - 1)) {
						portsLine += ",";
					}
				}
				
				// Lanzamos la aplicacion nativa
				var url = "afirma://websocket?ports=" + portsLine
					+ "&v=" + PROTOCOL_VERSION
					+ "&jvc=" + VERSION_CODE
					+ "&idsession=" + idSession;
				if (!showDialog) {
					url += "&dlgload=" + showDialog;
				}

				openUrl(url);
			}

			/** Comprobacion recursiva de la disponibilidad de la aplicacion en los distintos
			 * puertos hasta un maximo del numero de intentos indicados. */ 
			waitAppAndProcessRequest = function (ports, retries, url, successCB, errorCB, currentOperationVersion, currentConnectionVersion) {

				if (currentOperationVersion !== operationVersion || currentConnectionVersion !== connectionVersion) {
					return;
				}

				if (!connected) {
					if (retries > 0) {
						// Tratamos de conectar al websocket a traves de cualquiera de los posibles puertos
						for (var i = 0; !connected && i < ports.length; i++) {
							// Intentamos abrir el puerto si no hay un intento en marcha
							if (!websocketsClients[i]
								|| websocketsClients[i].readyState === WebSocket.CLOSED
								|| websocketsClients[i].readyState === WebSocket.CLOSING) {
									
								websocketsClients[i] = createWebSocket(ports[i], currentOperationVersion, currentConnectionVersion);
							} else {
								console.log("El anterior websocket en el puerto " + ports[i] + " sigue intentandolo, asi que no creamos otro");
						}
						}

						setTimeout(waitAppAndProcessRequest, AutoScript.AUTOFIRMA_LAUNCHING_TIME, ports, retries - 1, url, successCB, errorCB, currentOperationVersion, currentConnectionVersion);
					}
					else {
						//Se cierra el dialogo de espera
						Dialog.disposeSupportDialog();
	
						ports = AfirmaUtils.getRandomPorts(minPort, maxPort);
						
						errorCode = ErrorCode.Request.WEBSOCKET_INVOICE_APP.code;
						
						var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA,
															function (){execAppIntent(url, successCB, errorCB)}, 
															function (){errorCB("es.gob.afirma.standalone.ApplicationNotFoundException", ErrorCode.Request.WEBSOCKET_INVOICE_APP.message, errorCode);});
						if (!enabled) {
							errorCB("es.gob.afirma.standalone.ApplicationNotFoundException", ErrorCode.Request.WEBSOCKET_INVOICE_APP.message, errorCode);
						}
					}
				}
				else {
					// Enviamos la peticion
					console.log("Enviamos el mensaje al socket");
					processRequest(AutoScript.AUTOFIRMA_CONNECTION_RETRIES, currentOperationVersion, currentConnectionVersion);
				}
			}
			
			/**
			 * Crea el websocket con el comportamiento basico.
			 */
			function createWebSocket(port, currentOperationVersion, currentConnectionVersion) {
				var webSocket;
				
				console.log("Creamos WebSocket en el puerto " + port + "\nEstado anterior: " + connected + "\nSocket definido: " + ws);
				
				try {
					webSocket = new WebSocket(URL_REQUEST_PREFIX  + port);
				}
				catch (e) {
					console.log("Error estableciendo el WebSocket: " + e);
					Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA);
				}
				
				webSocket.onopen = function() {
					if (currentOperationVersion !== operationVersion || currentConnectionVersion !== connectionVersion) {
						detachWebSocket(this);
						this.close();
						return;
					}
					
					// Si ya se habia abierto el websocket, lo respetamos
					if (connected || !!ws) {
						console.log("El socket ya estaba abierto y no se actualizara");
						// Cerramos este socket, asegurandonos de que no se lanza ninguna
						// ningun evento
						this.onclose = function() {}
						this.close();
						return;
					}
					
					// Indicamos que la conexion esta activa y que el WebSocket activo es el actual 
					connected = true;
					ws = this;
					websocketsClients.length = 0;
					console.log("Se abre el socket en " + this.url);
				};
				
				webSocket.onclose = function(e) {
					if (currentConnectionVersion === connectionVersion && ws === this) {
						connected = false;
						console.log("Se cierra el socket. Codigo WebSocket de cierre en '" + ws.url + "': " + (e ? e.code : null));
						ws = null;
						processErrorResponse("java.lang.InterruptedException", ErrorCode.Communication.WEBSOCKET_CLOSE);
					}
				};

				webSocket.onmessage = function() {
					console.log("Procesado por defecto del mensaje");
				}
				
				webSocket.onerror = function(e) {
					console.log("Procesado por defecto del error");
				};
				
				return webSocket;
			}
			
			/**
			 * Intenta conectar con la aplicacion nativa mandando una peticion echo al puerto.
			 * Si la aplicacion responde lanzamos la ejecucion del servicio.
			 * Si la aplicacion no responde volvemos a lanzar cada 2 segundos otra peticion echo hasta que una
			 * peticion sea aceptada.
			 */
			function processRequest (retries, currentOperationVersion, currentConnectionVersion) {

				if (!connected || !ws || !isCurrentOperation(ws, currentOperationVersion, currentConnectionVersion)) {
					return;
				}
				var webSocket = ws;

				// Establecemos que se envie la peticion cuando responda algo
				webSocket.onmessage = function() {
					if (!isCurrentOperation(webSocket, currentOperationVersion, currentConnectionVersion)) {
						return;
					}
					console.log("Respuesta de la peticion de eco");
					webSocket.onmessage = function(evt) {
						if (isCurrentOperation(webSocket, currentOperationVersion, currentConnectionVersion)) {
							console.log("Respuesta obtenida de la operacion enviada");
							processResponse(evt.data);
						}
					};
					webSocket.send(currentOperationUrl);
				};
				
				// Establecemos que se reintente la conexion en caso de error
				webSocket.onerror = function(evt) {
					if (!isCurrentOperation(webSocket, currentOperationVersion, currentConnectionVersion)) {
						return;
					}
					console.log("Error en la comunicacion por websocket: " + evt);
					sendEcho(webSocket, idSession, retries - 1, currentOperationVersion, currentConnectionVersion);
				}
				
				// Enviamos una peticion de eco para comprobar que esta operativo, lo que despues hara que
				// se lance la operacion real como se establece en la sentencia anterior
				sendEcho(webSocket, idSession, retries, currentOperationVersion, currentConnectionVersion);
			};

			function isCurrentOperation(webSocket, currentOperationVersion, currentConnectionVersion) {
				return currentOperationVersion === operationVersion &&
					currentConnectionVersion === connectionVersion &&
					(!ws || ws === webSocket);
			}
			
			/** Envia una peticion de eco y, en caso de error, aplica un retardo y lo reintenta hasta
			 * un determinado numero de veces */
			sendEcho = function (webSocket, idSession, retries, currentOperationVersion, currentConnectionVersion) {

				if (!isCurrentOperation(webSocket, currentOperationVersion, currentConnectionVersion)) {
					return;
				}
				
				if (retries <= 0) {
					var enabled =  Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA,
																function (){sendEcho(webSocket, idSession, 1, currentOperationVersion, currentConnectionVersion)}, 
																function (){processErrorResponse("java.util.concurrent.TimeoutException", ErrorCode.Request.WEBSOCKET_INVOICE_APP);});
					if (!enabled) {
						processErrorResponse("java.util.concurrent.TimeoutException", ErrorCode.Request.WEBSOCKET_INVOICE_APP);
					}
					return;
				}
				
				if (webSocket.readyState === 1) {
					try {						
						webSocket.send("echo=-idsession=" + idSession + "@EOF");
						Dialog.disposeSupportDialog();
					}
					catch (ex) {
						console.log("Error en echo: " + ex);
						setTimeout(sendEcho, AutoScript.AUTOFIRMA_LAUNCHING_TIME, webSocket, idSession, retries - 1, currentOperationVersion, currentConnectionVersion);
					}
				}
				else {
					console.log("El socket aun no esta preparado");
					setTimeout(sendEcho, AutoScript.AUTOFIRMA_LAUNCHING_TIME, webSocket, idSession, retries - 1, currentOperationVersion, currentConnectionVersion);
				}
			}

			/**
			 * Procesa una respuesta del servicio, tratandola segun convenga si se trata de un error o segun sea
			 * el tipo de operacion que la envie.
			 */
			function processResponse (data) {
						
				// No se ha obtenido respuesta o se notifica la cancelacion
				if (data == undefined || data == null || data == "CANCEL") {
					processErrorResponse("es.gob.afirma.core.AOCancelledOperationException", ErrorCode.Functional.CANCELLED_OP);
					return;
				}
				
				// Se recibe un mensaje de espera, la operacion solicitada no ha terminado aun
				if (data == "#wait") {
					setTimeout(function() {
				        ws.send("getresult?idsession=" + idSession);
				    }, AUTOFIRMA_GETRESULT_TIME);
					return;
				}
				
				// Si se obtiene otro mensaje de error, se ejecuta la funcion callback de error
				if (data.length > 7 && data.substring(0, 4).toLowerCase() == "err-" && data.indexOf(":=") != -1) {
					var errorType;		
					if (data.substring(0, 7).toLowerCase() == "err-11:") { // Tipo de error asociado a la cancelacion de la operacion
						errorType = "es.gob.afirma.core.AOCancelledOperationException";
					} else {
						errorType = "java.lang.Exception";
					}

					// Se espera el formato "err-XX:= CODIGO - MENSAJE", donde CODIGO tiene exactamente 8 caracteres
					var errorCodeAndMessage = data.substring(data.indexOf(":=") + 2);
					if (errorCodeAndMessage.indexOf(" - ") != 8) {
						errorMessage = errorCodeAndMessage;
					}
					else {
						errorCode = errorCodeAndMessage.substring(0, 8)
						errorMessage = errorCodeAndMessage.substring(11);
					}
					processErrorResponse(errorType, errorCode, errorMessage);
					return;
				}
				
				// Error de memoria
				if (data == "MEMORY_ERROR") {
					processErrorResponse("es.gob.afirma.core.OutOfMemoryError", ErrorCode.Request.WEBSOCKET_MEMORY_ERROR);
					return;
				}
				
				// Se ha producido un error
				if (data.length > 4 && data.substring(0, 4) == "SAF_") {
					processErrorResponse("java.lang.Exception", data);
					return;
				}

				// Se ha producido un error y no se ha identificado el tipo
				if (data == "NULL") {
					processErrorResponse("java.lang.Exception", ErrorCode.Request.WEBSOCKET_UNKNOWN_ERROR);
					return;
				}

				// Operaciones de carga y guardado
				if (currentOperation == OPERATION_WITHOUT_RETURN) {
					processResponseWithoutReturn(data);
				}
				else if (currentOperation == OPERATION_LOAD) {
					processLoadResponse(data, false);
				}
				else if (currentOperation == OPERATION_MULTI_LOAD) {
					processLoadResponse(data, true);
				}
				else if (currentOperation == OPERATION_SELECT_CERTIFICATE) {
					processSelectCertificateResponse(data);
				}
				else if (currentOperation == OPERATION_BATCH) {
					processBatchResponse(data);
				}
				else if (currentOperation == OPERATION_SIGN) {
					processSignResponse(data);
				}
				else {
					console.log("Operacion desconocida. Se devuelve directamente su resultado.");
					if (!!successCallback) {
						var responseSuccessCallback = successCallback;
						setCallbacks(null, null);
						responseSuccessCallback(data);
					}
					else {
						console.log("No se ha proporcionado funcion callback para procesar el resultado de la operacion");
					}
				}
			}
			
			/**
			 * Procesa la respuesta cuando se detecta un error.
			 */
			function processErrorResponse(exception, errCode, errMessage) {
				errorType = exception;
				if (!!errMessage) {
					errorMessage = errMessage;
				} else {
					errorMessage = errCode.message;
				}
				if (!!errCode.code) {
					errorCode = errCode.code;
				} else {
					errorCode = errCode;
				}		
				if (!!errorCallback) {
					var responseErrorCallback = errorCallback;
					setCallbacks(null, null);
					responseErrorCallback(exception, errorMessage, errorCode);
				}
			}
			
			/**
			 * Procesa la respuesta de las operaciones de carga de ficheros.
			 */
			function processLoadResponse(data, multi) {

				// Compruebo si se trata de una respuesta valida de una operacion de carga/multicarga (load).
				// El separador "|"  distingue los pares "filename-1:dataBase64-1|filename-2:dataBase64-2...", uno por cada archivo cargado.
				// Devolveremos un array en el que cada posicion sera uno de estos pares: "filename-n:dataBase64-n".
				// La funcion de callback realizara el tratamiento deseado,
				// pudiendo obtener cada dato del par teniendo en cuenta el
				// separador ":"
				if (data.indexOf(":") <= 0) {
					processErrorResponse("java.lang.Exception", ErrorCode.Internal.WEBSOCKET_INVALID_RESP);
					return;
				}

				// Si no se proporciona funcion de exito, no se procesa la respuesta
				if (!successCallback) {
					console.log("No se ha proporcionado funcion callback para procesar el resultado del lote de firma");
					return;
				}
				
				// Nombre del fichero cargado o array de nombres si era mas de uno
				var filenames;
				// Contenido del fichero cargado o array de contenidos si era mas de uno
				var datasB64;
				
				var fileNamesDataBase64 = data.split("|");

				// Si solo se carga un fichero
				if (!multi) {

					var sepPos = fileNamesDataBase64[0].indexOf(":");

					filenames = fileNamesDataBase64[0].substring(0, sepPos);
					datasB64 = fileNamesDataBase64[0].substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/");
				}
				// Si se carga mas de un fichero
				else {

					filenames = new Array();
					datasB64 = new Array();

					for (i = 0; i < fileNamesDataBase64.length; i++) {
						var sepPos = fileNamesDataBase64[i].indexOf(":");

						filenames.push(fileNamesDataBase64[i].substring(0, sepPos));
						datasB64.push(fileNamesDataBase64[i].substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/"));
					}

				}

				if (!!successCallback) {
					var responseSuccessCallback = successCallback;
					setCallbacks(null, null);
					responseSuccessCallback(filenames, datasB64);
				}
				else {
					console.log("No se ha proporcionado funcion callback a la que notificar el resultado de la carga de datos");
				}
			}
			
			/**
			 * Procesa la respuesta de una operacion que no requiere que se procese el resultado.
			 */
			function processResponseWithoutReturn(data) {
				// Termina bien y no devuelve ningun resultado
				if (data == "OK" || data == "SAVE_OK") {
					// Si no se ha indicado funcion de guardado, entonces no se hace nada
					if (!!successCallback) {
						var responseSuccessCallback = successCallback;
						setCallbacks(null, null);
						responseSuccessCallback(data);
					}
					else {
						console.log("No se ha proporcionado funcion callback a la notificar el resultado");
					}
				}
				// Termina mal
				else {
					processErrorResponse("java.lang.Exception", ErrorCode.Request.WEBSOCKET_UNKNOWN_ERROR);
				}
			}


			/**
			 * Procesa la respuesta de una operacion de seleccion de certificado.
			 */
			function processSelectCertificateResponse(data) {
				if (!!successCallback) {
					var responseSuccessCallback = successCallback;
					setCallbacks(null, null);
					responseSuccessCallback(data.replace(/\-/g, "+").replace(/\_/g, "/"));
				}
				else {
					console.log("No se ha proporcionado funcion callback para devolver el certificado seleccionado");
				}
			}

			/**
			 * Procesa la respuesta de una operacion que firma de lote.
			 */
			function processBatchResponse(data) {
				if (!!successCallback) {
					var result;
					var certificate = null;
					var sepPos = data.indexOf("|");
					if (sepPos == -1) {
						result = data;
					}
					else {
						result = data.substring(0, sepPos).replace(/\-/g, "+").replace(/\_/g, "/");
						certificate = data.substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/");
					}
					
					try {
						result = AfirmaUtils.parseJSONData(result);
					}
					catch (e) {}
					
					
					if (!!successCallback) {
						var responseSuccessCallback = successCallback;
						setCallbacks(null, null);
						responseSuccessCallback(result, certificate);
					}
					else {
						console.log("No se ha proporcionado funcion callback a la que devolver el resultado del lote");
					}
				}
				else {
					console.log("No se ha proporcionado funcion callback para procesar el resultado del lote de firma");
				}
			}
			
			/**
			 * Procesa la respuesta de una operacion de firma.
			 */
			function processSignResponse(data) {
								
				// Si no se proporciona funcion de exito, no se procesa la respuesta
				if (!successCallback) {
					console.log("No se ha proporcionado funcion callback para procesar el resultado de la firma");
					return;
				}
				
				// Interpretamos el resultado como un base 64 y el certificado y los datos cifrados
				var signature;
				var certificate = null;
				var extraInfo = null;
				var sepPos = data.indexOf("|");
				
				if (sepPos == -1) {
					signature = Base64.decode(data, true).replace(/\-/g, "+").replace(/\_/g, "/");
				}
				else {
					certificate = data.substring(0, sepPos).replace(/\-/g, "+").replace(/\_/g, "/");
					var sepPos2 = data.indexOf("|", sepPos + 1);
					if (sepPos2 == -1) {
						signature = data.substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/");
					}
					else {
						signature = data.substring(sepPos + 1, sepPos2).replace(/\-/g, "+").replace(/\_/g, "/");
						extraInfo = Base64.decode(data.substring(sepPos2), true);
					}
				}

				if (!!successCallback) {
					var responseSuccessCallback = successCallback;
					setCallbacks(null, null);
					responseSuccessCallback(signature, certificate, extraInfo);
				}
				else {
					console.log("No se ha proporcionado funcion callback a la que devolver la firma generada");
				}
			}
			
			/** Crea un objeto con los parametros indicados. */
			function createKeyValuePair(key, value, avoidUrlEncoding) {
				var data  = new Object();
				data.key = key;
				data.value = value;
				data.avoidEncoding = !!avoidUrlEncoding;
				return data;
			}
			
			/** 
			 * Funcion para la comprobacion de existencia del objeto. Siempre devuelve
			 * la cadena "Cliente JavaScript".
			 */
			function echo () {
				return "Cliente JavaScript";
			}
			
			/**
			 * Recupera el mensaje de error asociado al ultimo error capturado.
			 */
			function getErrorMessage () {
				return errorMessage;
			}

			/**
			 * Recupera el tipo del ultimo error capturado.
			 */
			function getErrorType () {
				return errorType;
			}

			/**
			 * Recupera el codigo completo del ultimo error capturado.
			 */
			function getErrorCode () {
				return errorCode;
			}
			
			/**
			 * Recupera el numero de codigo del ultimo error capturado.
			 */
			function getErrorCodeNumber () {
				return !!errorCode ? errorCode.substring(2) : null;
			}

			/* Metodos que publicamos del objeto AppAfirmaWebSocketClient */
			return {
				echo : echo,
				setKeyStore : setKeyStore,
				setPortRange : setPortRange,
				sign : sign,
				coSign : coSign,
				counterSign : counterSign,
				signBatchJSON : signBatchJSON,
				signBatchXML : signBatchXML,
				selectCertificate : selectCertificate,
				saveDataToFile : saveDataToFile,
				signAndSaveToFile : signAndSaveToFile,
				getFileNameContentBase64: getFileNameContentBase64,
				getMultiFileNameContentBase64 : getMultiFileNameContentBase64,
				setStickySignatory : setStickySignatory,
				setLocale : setLocale,
				setLocaleMessages : setLocaleMessages,
				getErrorMessage : getErrorMessage,
				getErrorType : getErrorType,
				getErrorType : getErrorCode,
				getErrorCodeNumber : getErrorCodeNumber
			}
		});

		/**
		 * Cliente para la conexi&oacute;n con Autofirma a traves de una conexion directa
		 * por un socket seguro.
		 */
		var AppAfirmaJSSocket = ( function (clientAddress, window, undefined) {

			var PROTOCOL_VERSION = 3;
			
			/**
			 *  Atributos para la configuracion del objeto sustituto del applet Java de firma
			 */
			var errorMessage = '';
			var errorType = '';
			var errorCode = '';

			/** Puerto a traves del que se ha conectado con la aplicacion nativa. */
			var port = "";
			
			var idSession;
			
			/* Tiempo de retardo para peticiones */
			var WAITING_TIME = 500;
			
			var URL_REQUEST_PREFIX = "https://127.0.0.1:";
			
			/* Respuesta del socket a la peticion realizada */
			var totalResponseRequest = "";
			
			/* Numero de fragmentos recibidos del socket */
			var recibidos = 0;
			
			/* Variable de control para la operacion seleccion de certificado */ 
			var isSelectCertOperation = false;
			
			/* Variable de control para la operacion guardar */
			var isSaveOperation = false;
						
			/* Variable de control para la operacion batch */
			var isBatchOperation = false;
			
			/* URL de la peticion HTTPS */
			var urlHttpRequest = "";
			
			/* Maxima longitud permitida para una URL. Si la url se excede se divide
			 * la peticion en fragmentos. Con Internet Explorer y Firefox a partir de
			 * la version 49 se producen corrupciones de datos con el valor original
			 * de 1Mb, asi que se reduce este a un valor seguro para ese navegador. */
			var URL_MAX_SIZE = Platform.isInternetExplorer() ? 12000 : Platform.isFirefox() ? 458752 : 1048576;
			
			/* Indica si se ha establecido la conexion o no */
			var connection = false;
		
			/* Almacen de claves cargado por defecto */
			var defaultKeyStore = null;

			/* Funcion callback que se lanza al obtener un resultado */ 
			var successCallback = null;
			
			/* Funcion error callback */
			var errorCallback = null;

			/* URL de la operacion que se solicita actualmente. */
			var currentOperationUrl = null;
			
			/* Limite inferior del rango donde buscar el puerto a abrir. */ 
			var minPort = null;
			
			/* Limite superior del rango donde buscar el puerto a abrir. */ 
			var maxPort = null;
						
			/* Establece el rango del que se obtendran los puertos aleatorios.
			 * Si solo se indica un valor, siempre se usara ese puerto. */
			var setPortRange = function (minRangeLimit,  maxRangeLimit) {
				minPort = minRangeLimit;
				maxPort = maxRangeLimit;
			}
			
			/**
			 * Establece el almacen de certificados de que se debe utilizar por defecto.
			 */
			function setKeyStore (keystore) {
				defaultKeyStore = keystore;
			}
			
			/**
			 * Inicia el proceso de seleccion de certificado.
			 */
			function selectCertificate (extraParams, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				selectCertByService(extraParams);
			}

			function selectCertByService (extraParams) {
				
				var data = new Object();
				data.op = generateDataKeyValue ("op", "selectcert");
				data.properties = generateDataKeyValue ("properties", extraParams != null ? Base64.encode(extraParams) : null);
				data.keystore = generateDataKeyValue ("keystore", defaultKeyStore != null ? defaultKeyStore : null);
				data.ksb64 = generateDataKeyValue ("ksb64", defaultKeyStore != null ? Base64.encode(defaultKeyStore) : null);
				data.sticky = generateDataKeyValue ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = generateDataKeyValue ("resetsticky", resetStickySignatory);
				}
				
				execAppIntent(buildUrl(data));
			}
			
			/**
			 * Inicia el proceso de firma electronica.
			 * Implementada en el applet Java de firma
			 */
			function sign (dataB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				signByService("sign", dataB64, algorithm, format, extraParams);
			}

			/**
			 * Inicia el proceso de cofirma de una firma electr&oacute;nica. 
			 * Implementada en el applet Java de firma.
			 */
			function coSign (signB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				signByService("cosign", signB64, algorithm, format, extraParams);
			}

			/**
			 * Inicia el proceso de contrafirma de una firma electr&oacute;nica.
			 * Implementada en el applet Java de firma. 
			 */
			function counterSign (signB64, algorithm, format, extraParams, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				signByService("countersign", signB64, algorithm, format, extraParams);
			}

			/**
			 * Realiza una operacion de firma/multifirma comunicandose con la aplicacion nativa por socket.
			 * @param signId Identificador de la operacion a realizar (sign, cosign y countersign).
			 * @param dataB64 Datos o firma en base 64.
			 * @param algorithm Algoritmo de firma.
			 * @param format Formato de firma.
			 * @param extraParams Par&aacute;metros para la configuraci&oacute;n de la operaci&oacute;n.
			 */
			function signByService (signId, dataB64, algorithm, format, extraParams) {

				if (dataB64 == undefined || dataB64 == "") {
					dataB64 = null;
				}

				if (dataB64 != null && !isValidUrl(dataB64)) {
					dataB64 = dataB64.replace(/\+/g, "-").replace(/\//g, "_");
				}

				var data = generateDataToSign(signId, algorithm, format, extraParams, dataB64, defaultKeyStore);
				
				execAppIntent(buildUrl(data));
			}

			/**
			 * Inicia el proceso de firma por lotes.
			 */
			function signAndSaveToFile (opId, dataB64, algorithm, format, extraParams, outputFileName, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				signAndSaveFileByService(opId, dataB64, algorithm, format, extraParams, outputFileName);
			}

			/**
			 * Realiza una operacion de firma/multifirma seguida del guardado del resultado comunicandose
			 * con la aplicacion nativa por socket.
			 * @param signId Identificador de la operacion a realizar (sign, cosign y countersign).
			 * @param dataB64 Datos o firma en base 64.
			 * @param algorithm Algoritmo de firma.
			 * @param format Formato de firma.
			 * @param extraParams Parametros para la configuraci&oacute;n de la operaci&oacute;n.
			 */
			function signAndSaveFileByService (signId, dataB64, algorithm, format, extraParams, outputFileName) {

				if (dataB64 == undefined || dataB64 == "") {
					dataB64 = null;
				}

				if (dataB64 != null && !isValidUrl(dataB64)) {
					dataB64 = dataB64.replace(/\+/g, "-").replace(/\//g, "_");
				}

				var data = generateDataToSignAndSave(signId, algorithm, format, extraParams, outputFileName, dataB64, defaultKeyStore);

				execAppIntent(buildUrl(data));
			}

			/**
			 * Inicia el proceso de firma por lotes.
			 */
			function signBatchXML (batchB64, batchPreSignerUrl, batchPostSignerUrl, extraParams, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				signBatchByService(batchB64, batchPreSignerUrl, batchPostSignerUrl, extraParams, false);
			}
			
			/**
			 * Inicia el proceso de firma por lotes con JSON.
			 */	
			function signBatchJSON (jsonRequestB64, batchPreSignerUrl, batchPostSignerUrl, certFilters, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				signBatchByService(jsonRequestB64, batchPreSignerUrl, batchPostSignerUrl, certFilters, true);
			}
			
			function signBatchByService (batchB64, batchPreSignerUrl, batchPostSignerUrl, certFilters, isJson) {
				
				if (batchB64 == undefined || batchB64 == "") {
					batchB64 = null;
				}
				
				if (batchB64 != null) {
					batchB64 = batchB64.replace(/\+/g, "-").replace(/\//g, "_");
				}
				
				var data = generateDataToBatch(defaultKeyStore, batchPreSignerUrl, batchPostSignerUrl, certFilters, batchB64, isJson);
				execAppIntent(buildUrl(data));
			}
			
			/**
			 * Genera el objeto con los datos de la transaccion para la firma
			 */
			function generateDataToBatch(keystore, batchPreSignerUrl, batchPostSignerUrl, certFilters, batchB64, isJson) {
				var data = new Object();
				data.op = generateDataKeyValue("op","batch");
				data.keystore = generateDataKeyValue("keystore", keystore != null ? keystore : null);
				data.ksb64 = generateDataKeyValue ("ksb64", keystore != null ? Base64.encode(keystore) : null);
				data.batchpresignerurl = generateDataKeyValue("batchpresignerurl", batchPreSignerUrl);
				data.batchpostsignerurl = generateDataKeyValue("batchpostsignerurl", batchPostSignerUrl);
				data.properties = generateDataKeyValue ("properties", certFilters != null ? Base64.encode(certFilters) : null);
				data.dat = generateDataKeyValue ("dat",  batchB64 == "" ? null : batchB64);
				data.needcert = generateDataKeyValue ("needcert",  true);
				data.sticky = generateDataKeyValue ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = generateDataKeyValue ("resetsticky", resetStickySignatory);
				}
				data.appname = generateDataKeyValue ("appname", !appName ? appName : DOMAIN_NAME);
				
				if (isJson) {
					data.jsonbatch = generateDataKeyValue ("jsonbatch", true);	
				}
				
				if (localBatchProcess) {
					data.localBatchProcess = generateDataKeyValue ("localBatchProcess",  true);
				}

				return data;
			}

			/**
			 * Construye una URL para la invocaci&oacute;n de Autofirma nativo.
			 * paramsObject: Par\u00E1metros para la configuraci\u00F3n de la operaci\u00F3n.
			 */
			function buildUrl (paramsObject) {

				// Array con los parametros de llamada
				var params = [];
				
				// Si se establecio una version minima del cliente de firma, se notifica
				if (minimumClientVersion) {
					params.push(generateDataKeyValue("mcv", minimumClientVersion));
				}
				
				// Convertimos el objeto con los parametros en un array del tipo key value
				for (var x in paramsObject){
				  params.push(paramsObject[x]);
				}

				var intentURL = 'afirma://' + encodeURIComponent(paramsObject.op.value) + '?';	// Agregamos como dominio el identificador del tipo de operacion
				for (var i = 0; i < params.length; i++) {
					if (params[i].value != null && params[i].value != "null") {
						intentURL += (i != 0 ? '&' : '') + params[i].key + '=' + encodeURIComponent(params[i].value); 
					}
				}
				return intentURL;
			}
			
			execAppIntent = function (url) {

				// Primera ejecucion, no hay puerto definido
				if (port == "") {
					// Calculamos los puertos
					var ports = AfirmaUtils.getRandomPorts(minPort, maxPort);
					try {
						// Invocamos a la aplicacion nativa
						openNativeApp(ports);
						// Enviamos la peticion a la app despues de esperar un tiempo prudencial
						setTimeout(executeEchoByServiceByPort, AutoScript.AUTOFIRMA_LAUNCHING_TIME, ports, url);
					} catch (e){
						var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA,
																	function (){execAppIntent(url);}, 
																	function (){errorServiceResponseFunction("java.lang.IOException", ErrorCode.Request.SOCKET_INVOICE_APP.message, ErrorCode.Request.SOCKET_INVOICE_APP);});
						if (!enabled) {
							errorServiceResponseFunction("java.lang.IOException", ErrorCode.Request.SOCKET_INVOICE_APP.message, ErrorCode.Request.SOCKET_INVOICE_APP);
						}
					}
				}
				// Se ha ejecutado anteriormente y tenemos un puerto calculado.
				else {
					connection = false;
					executeEchoByService (port, url, AutoScript.AUTOFIRMA_CONNECTION_RETRIES)
				}
			}

		
			function openNativeApp (ports) {
			
				// Mostramos el dialogo de carga
				Dialog.showLoadingDialog();
			
				var portsLine = "";
				for (var i = 0; i < ports.length; i++) {
					portsLine += ports[i];
					if (i < (ports.length - 1)) {
						portsLine += ",";
					}
				}
				idSession = AfirmaUtils.generateNewIdSession();
				
				// Lanzamos la aplicacion nativa
				var url = "afirma://service?ports=" + portsLine
					+ "&v=" + PROTOCOL_VERSION
					+ "&jvc=" + VERSION_CODE
					+ "&idsession=" + idSession;
				if (!showDialog) {
					url += "&dlgload=" + showDialog;
				}

				openUrl(url);
			}

			/**
			 * Genera el objeto con los datos de la transaccion para la operacion
			 * de firma/multifirma
			 */
			function generateDataToSign(signId, algorithm, format, extraParams, dataB64, keystore) {
				var data = new Object();
				data.op = generateDataKeyValue("op", signId);
				data.keystore = generateDataKeyValue ("keystore", keystore != null ? keystore : null);
				data.ksb64 = generateDataKeyValue ("ksb64", keystore != null ? Base64.encode(keystore) : null);
				data.algorithm = generateDataKeyValue ("algorithm", algorithm);
				data.format = generateDataKeyValue ("format", format); 
				data.properties = generateDataKeyValue ("properties", extraParams != null ? Base64.encode(extraParams) : null);
				data.dat = generateDataKeyValue ("dat", dataB64 == "" ? null : dataB64);
				data.sticky = generateDataKeyValue ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = generateDataKeyValue ("resetsticky", resetStickySignatory);
				}
				data.appname = generateDataKeyValue ("appname", !appName ? appName : DOMAIN_NAME);
				if (serviceTimeout != null && serviceTimeout >= 0) {
					data.servicetimeout = generateDataKeyValue ("servicetimeout", serviceTimeout, true);
				}

				return data;
			}

			/**
			 * Genera el objeto con los datos de la transaccion para la operacion
			 * de firma/multifirma seguida del guardado del resultado
			 */
			function generateDataToSignAndSave(signId, algorithm, format, extraParams, outputFileName, dataB64, keystore) {
				var data = new Object();
				data.op = generateDataKeyValue("op", "signandsave");
				data.cryptoOp = generateDataKeyValue("cop", signId);
				data.keystore = generateDataKeyValue ("keystore", keystore != null ? keystore : null);
				data.ksb64 = generateDataKeyValue ("ksb64", keystore != null ? Base64.encode(keystore) : null);
				data.algorithm = generateDataKeyValue ("algorithm", algorithm);
				data.format = generateDataKeyValue ("format", format);
				data.properties = generateDataKeyValue ("properties", extraParams != null ? Base64.encode(extraParams) : null);
				data.filename = generateDataKeyValue ("filename", outputFileName);
				data.dat = generateDataKeyValue ("dat", dataB64 == "" ? null : dataB64);
				data.sticky = generateDataKeyValue ("sticky", stickySignatory);
				if (resetStickySignatory) {
					data.resetSticky = generateDataKeyValue ("resetsticky", resetStickySignatory);
				}
				data.appname = generateDataKeyValue ("appname", !appName ? appName : DOMAIN_NAME);
				if (serviceTimeout != null && serviceTimeout >= 0) {
					data.servicetimeout = generateDataKeyValue ("servicetimeout", serviceTimeout, true);
				}

				return data;
			}
			
			/**
			 * Genera el objeto con los datos de la transaccion para la operacion
			 * de carga/multicarga
			 */
			function generateDataToLoad(loadId, title, extensions, description, filePath, multiload) {
				var data = new Object();
				data.op = generateDataKeyValue("op", loadId);
				data.title = generateDataKeyValue("title", title);
				data.extensions = generateDataKeyValue("exts", extensions);
				data.description = generateDataKeyValue("desc", description);
				data.filePath = generateDataKeyValue("filePath", filePath);
				data.multiload = generateDataKeyValue("multiload", multiload);
				return data;
			}
			
			function executeEchoByServiceByPort (ports, url) {
				connection = false;
				var semaphore = new Object();
				semaphore.locked = false;
				for (var i = 0; !connection && i < ports.length; i++) {
					executeEchoByService (ports[i], url, AutoScript.AUTOFIRMA_CONNECTION_RETRIES, semaphore);
				}
			}

			/**
			* Intenta conectar con la aplicacion nativa mandando una peticion echo al puerto.
			* Si la aplicacion responde lanzamos la ejecucion del servicio.
			* Si la aplicacion no responde volvemos a lanzar cada 2 segundos otra peticion echo hasta que una
			* peticion sea aceptada.
			*/
			function executeEchoByService (currentPort, url, timeoutResetCounter, semaphore) {
				
				// Almacenamos la URL en una propiedad global que se mantendra siempre actualizada porque
				// al invocar muchas peticiones consecutivas, en caso de introducir un retardo con setTimeout,
				// queremos que las peticiones se realicen siempre para la ultima operacion establecida y no
				// la que hubiese antes de empezar la espera (lo que ocurriria si le pasasemos la URL como
				// parametro).
				currentOperationUrl = url;
				
				var httpRequest = getHttpRequest();
				httpRequest.open("POST", URL_REQUEST_PREFIX + currentPort + "/afirma", true);
				httpRequest.setRequestHeader("Content-type", "application/x-www-form-urlencoded");
				httpRequest.onreadystatechange = function() {
					if (httpRequest.readyState == 4 && httpRequest.status == 200 && Base64.decode(httpRequest.responseText, true) == "OK" && !connection) {
						port = currentPort;
						urlHttpRequest = URL_REQUEST_PREFIX + port + "/afirma";
						connection = true;
						if (semaphore) {
							semaphore.locked = true;
						}
						// Comprobamos si es una operacion de seleccion de certificado
						isSelectCertOperation = currentOperationUrl.indexOf("afirma://selectcert") > -1;
						// Comprobamos si es una operacion de guardado.
						isSaveOperation = currentOperationUrl.indexOf("afirma://save") > -1;
						// Comprobamos si es una operacion de firma por lotes
						isBatchOperation = currentOperationUrl.indexOf("afirma://batch") > -1;
						executeOperationByService();
					}
					else if ((!semaphore || !semaphore.locked) && !connection && httpRequest.readyState != 2 && httpRequest.readyState != 3) {
						timeoutResetCounter--;
						
						// Si ya se conecto antes con la aplicacion pero ahora llevamos la mitad de los intentos
						// sin conectar, consideramos que se ha tumbado y hay que relanzarla
						if (port != "" && timeoutResetCounter < AutoScript.AUTOFIRMA_CONNECTION_RETRIES/2) {
							port = "";
							if (semaphore) {
								semaphore.locked = true;
							}
							timeoutResetCounter = AutoScript.AUTOFIRMA_CONNECTION_RETRIES;
							execAppIntent(currentOperationUrl);							
						}
						// Si hemos agotado todos los reintentos consideramos que la aplicacion no esta instalada
						else if (timeoutResetCounter == 0) {
							if (!semaphore || !semaphore.locked) {
								if (semaphore) {
									semaphore.locked = true;
								}
								var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA,
																			function (){execAppIntent(url)},
																			function (){errorServiceResponseFunction("es.gob.afirma.standalone.ApplicationNotFoundException", ErrorCode.Request.SOCKET_INVOICE_APP.message, ErrorCode.Request.SOCKET_INVOICE_APP);});
								if (!enabled) {
									errorServiceResponseFunction("es.gob.afirma.standalone.ApplicationNotFoundException", ErrorCode.Request.SOCKET_INVOICE_APP.message, ErrorCode.Request.SOCKET_INVOICE_APP);
								}
							}
							return;
						}
						// Aun quedan reintentos
						else {
							setTimeout(executeEchoByServiceDelayed, AutoScript.AUTOFIRMA_LAUNCHING_TIME, currentPort, timeoutResetCounter, semaphore);
						}
					}
				}
				
				if (!connection) {
					// Mandamos un echo con - por lo que las variables de control se resetearan
					// Se anade EOF para que cuando el socket SSL lea la peticion del buffer sepa
					// que ha llegado al final y no se quede en espera
					httpRequest.send("echo=-idsession=" + idSession + "@EOF");
					//console.log("probamos puerto " +currentPort)
				}
			}

			/** Funcion que ejecuta la llamada a la funcion eco previa a una llamada de operacion
			 * de tal forma que esta preparada para ser lanzada desde un setTimeout. Esta funcion
			 * toma la URL de la operacion de la variable global "currentOperationUrl" ya que, en
			 * una ejecucion rapida de firmas en serie, si se pasase por parametro, en el momento
			 * de la ejecucion podria ejecutar la operacion con una URL de una operacion anterior. */
			function executeEchoByServiceDelayed (currentPort, timeoutResetCounter, semaphore) {
				executeEchoByService (currentPort, currentOperationUrl, timeoutResetCounter, semaphore);
			}
			
			
			/**
			* Comprueba si hay que dividir los datos que se se mandan a la aplicacion nativa.
			* Si hay que dividirlos se llama a la funcion executeOperationRecursive.
			* Si cabe en un solo envio se manda directamente.
			*/
			function executeOperationByService () {
				
				var url = currentOperationUrl;
				
				// Si el envio se debe fragmentar, llamamos a una funcion que se encarga
				// de mandar la peticion recursivamente
				if (url.length > URL_MAX_SIZE) {
					executeOperationRecursive(url, 1, Math.ceil(url.length/URL_MAX_SIZE));
					return;
				}
				
				var httpRequest = getHttpRequest();
				httpRequest.open("POST", urlHttpRequest, true);
				httpRequest.setRequestHeader("Content-type","application/x-www-form-urlencoded");
				
				// El envio no se fragmenta
				httpRequest.onreadystatechange = function() {
					if (httpRequest.status == 404) {
						errorServiceResponseFunction("java.lang.IOException", httpRequest.responseText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
					}
					// Las operaciones que no requieren respuesta, llaman directamente a la funcion de exito 
					if (isSaveOperation) {
						if (httpRequest.readyState == 4 && Base64.decode(httpRequest.responseText) != "") {
							successServiceResponseFunction(Base64.decode(httpRequest.responseText));
						}
						return;
					}
					// El resto de operaciones deben componer el resultado
					else {
						if (httpRequest.readyState == 4 && httpRequest.status == 200 && httpRequest.responseText != "") {
							if (Base64.decode(httpRequest.responseText) == "MEMORY_ERROR"){
								errorServiceResponseFunction("java.lang.OutOfMemoryError", "Problema de memoria en servidor", ErrorCode.Request.SOCKET_MEMORY_ERROR);
								return;
							}
							// Juntamos los fragmentos
							totalResponseRequest = "";
							addFragmentRequest (1, Base64.decode(httpRequest.responseText, true));
						}
						// Volvemos a mandar la peticion si no manda texto en la respuesta y la peticion esta en estado ready
						else if (httpRequest.responseText == "" && httpRequest.status == 0 && httpRequest.readyState == 0) {
							setTimeout(executeOperationByService, WAITING_TIME);
						}
					}
				}
				try {
					httpRequest.onerror = function(e) {
						// status error 0 es que no se ha podido comunicar con la aplicacion
						if (e.target.status == 0) {
							errorServiceResponseFunction("java.lang.IOException", "Se ha perdido la conexion con la aplicacion Autofirma " + e.target.statusText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
						}
						// error desconocido 
						else {
							errorServiceResponseFunction("java.lang.IOException", "Ocurrio un error de red en la llamada al servicio de firma "+e.target.statusText, ErrorCode.Communication.SOCKET_NETWORK_ERROR);
						}
					}
				}
				catch (e) {
					// Vacio
				}
				// se anade EOF para que cuando el socket SSL lea la peticion del buffer sepa que ha llegado al final y no se quede en espera
				httpRequest.send("cmd=" + Base64.encode(url, true) + "idsession=" + idSession + "@EOF");
			}
			
			/**
			* Manda los datos a la aplicacion nativa en varios fragmentos porque ha habido que dividir los datos.
			* Se va mandando cada peticion cuando se reciba la anterior.
			*/
			function executeOperationRecursive (url, i, iFinal) {
				
				var httpRequest = getHttpRequest();
				httpRequest.open("POST", urlHttpRequest, true);
				httpRequest.setRequestHeader("Content-type","application/x-www-form-urlencoded");
				var urlToSend = url.substring(((i-1) * URL_MAX_SIZE), Math.min(URL_MAX_SIZE * i, url.length));
				httpRequest.onreadystatechange = function () {
					if (httpRequest.status == 404) {
						errorServiceResponseFunction("java.lang.Exception", httpRequest.responseText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
						return;
					}
					// Respuesta afirmativa, hay que mandar mas fragmentos
					if (httpRequest.readyState == 4 && httpRequest.status == 200 && httpRequest.responseText != "" ) {
						recibidos++;
						
						// Faltan mas peticiones por enviar
						if (Base64.decode(httpRequest.responseText, true) == "MORE_DATA_NEED") {
							if (recibidos < iFinal ){
								//console.log("recibido el fragmento "+recibidos + "de "+iFinal)
								executeOperationRecursive(url, i+1, iFinal);
							}
						}
						// Todas las peticiones se han recibido, hay que mandar operacion firma
						// Respuesta es OK
						else if (Base64.decode(httpRequest.responseText, true) == "OK") {
							if(recibidos == iFinal){
								//console.log("recibido todo, realizamos la operacion");
								recibidos = 0;
								doFirm();
							}
						}
						else if(Base64.decode(httpRequest.responseText) == "MEMORY_ERROR"){
							successServiceResponseFunction(Base64.decode(httpRequest.responseText));
						}
					}
					else if (httpRequest.responseText == "" && httpRequest.status == 0 && httpRequest.readyState == 0) {
						setTimeout(executeOperationRecursive, WAITING_TIME, url, i, iFinal);
					}
				}
				try {
					httpRequest.onerror = function(e) { 
						// Status error 0 es que no se ha podido comunicar con la aplicacion
						if (e.target.status == 0){
							errorServiceResponseFunction("java.lang.IOException", "Se ha perdido la conexion con la aplicacion Autofirma " + e.target.statusText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
						}
						// Error desconocido 
						else{
							errorServiceResponseFunction("java.lang.IOException", "Ocurrio un error de red en la llamada al servicio de firma "+e.target.statusText, ErrorCode.Communication.SOCKET_NETWORK_ERROR);
						}
					}
				}
				catch (e) {
					// Vacio
				}
				// Se anade EOF para que cuando el socket SSL lea la peticion del buffer sepa que ha llegado al final y no se quede en espera
				httpRequest.send("fragment=@" + i + "@" + iFinal + "@"  + Base64.encode(urlToSend, true) + "idsession=" + idSession +"@EOF");
				//console.log("mandado parte "+i+" de"+iFinal);
	
			}
			
			/**
			 * Realiza una operacion que se ha mandando en varios fragmentos.
			 */
			function doFirm () {
				httpRequest = getHttpRequest();
				httpRequest.open("POST", urlHttpRequest, true);
				httpRequest.setRequestHeader("Content-type","application/x-www-form-urlencoded");
				httpRequest.onreadystatechange = function() {

					if (httpRequest.status == 404) {
						errorServiceResponseFunction("java.lang.Exception", httpRequest.responseText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
					}

					// Se ha realizado la operacion save, no controlamos reintentos ni el exito de la peticion
					// porque no requiere respuesta
					if (isSaveOperation) {
						if (httpRequest.readyState == 4 && Base64.decode(httpRequest.responseText) != "") {
							successServiceResponseFunction(Base64.decode(httpRequest.responseText));
						}
						return;
					}
					else {
						if (httpRequest.readyState == 4 && httpRequest.status == 200 && httpRequest.responseText != "") {
							if(Base64.decode(httpRequest.responseText) == "MEMORY_ERROR"){
								successServiceResponseFunction(Base64.decode(httpRequest.responseText));
							}
							totalResponseRequest = "";
							addFragmentRequest (1, Base64.decode(httpRequest.responseText, true));
						}
						// No recibimos la respuesta, volvemos a llamar.
						else {
							if (httpRequest.status == 0 && httpRequest.readyState == 0 ) {
								setTimeout(doFirm, WAITING_TIME);	
							}
						}
					}
				}
				try {
					httpRequest.onerror = function(e) { 
						// status error 0 es que no se ha podido comunicar con la aplicacion
						if (e.target.status == 0){
							errorServiceResponseFunction("java.lang.IOException", "Se ha perdido la conexion con la aplicacion Autofirma " + e.target.statusText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
						}
						// error desconocido 
						else{
							errorServiceResponseFunction("java.lang.IOException", "Ocurrio un error de red en la llamada al servicio de firma "+e.target.statusText, ErrorCode.Communication.SOCKET_NETWORK_ERROR);
						}
					}
				}
				catch (e) {
					// Vacio
				}
				httpRequest.send("firm=idsession=" + idSession +"@EOF");
			}

			/**
			 * Se encarga de solicitar y montar la respuesta de la operacion realizada.
			 */
			function addFragmentRequest (part, totalParts){
				httpRequest = getHttpRequest();
				httpRequest.open("POST", urlHttpRequest, true);
				httpRequest.setRequestHeader("Content-type","application/x-www-form-urlencoded");
				httpRequest.onreadystatechange = function() {
					if (httpRequest.readyState == 4 && httpRequest.status == 200 && httpRequest.responseText != "") {
						if(Base64.decode(httpRequest.responseText) == "MEMORY_ERROR"){
							errorServiceResponseFunction("java.lang.OutOfMemoryError", "Problema de memoria en servidor", ErrorCode.Request.SOCKET_MEMORY_ERROR);
							return;
						}
						//console.log("recibida la parte " + part);
						totalResponseRequest += Base64.decode(httpRequest.responseText, true);
						// Si estan todas las partes llamamos al successcallback
						if (part == totalParts) {

							//Se cierra el dialogo de espera
							Dialog.disposeSupportDialog();
							
							// Es una operacion de firma por lotes y tiene un callback propio
							if (isBatchOperation) {
								successBatchResponseFunction(totalResponseRequest);
								isBatchOperation = false;
							}
							// Es una operacion de seleccion de certificados y tiene un callback propio
							else if (isSelectCertOperation) {
								successSelectCertServiceResponseFunction(totalResponseRequest);
								isSelectCertOperation = false;
							}
							// Es cualquier otra operacion que requiere respuesta
							else {
								successServiceResponseFunction(totalResponseRequest);
							}
							totalResponseRequest = "";
						}
						else {
							addFragmentRequest(part + 1, totalParts);
						}
					}
					else {
						if (httpRequest.responseText == "" && httpRequest.status == 0 && httpRequest.readyState == 0){
							setTimeout(addFragmentRequest, WAITING_TIME, part, totalParts);
						}
					}
				}
				try {
					httpRequest.onerror = function(e) { 
						// status error 0 es que no se ha podido comunicar con la aplicacion
						if (e.target.status == 0){
							errorServiceResponseFunction("java.lang.IOException", "Se ha perdido la conexion con la aplicacion Autofirma " + e.target.statusText, ErrorCode.Communication.SOCKET_CONNECTING_APP);
						}
						// error desconocido 
						else{
							errorServiceResponseFunction("java.lang.IOException", "Ocurrio un error de red en la llamada al servicio de firma "+e.target.statusText, ErrorCode.Communication.SOCKET_NETWORK_ERROR);
						}
					}
				}
				catch (e) {
					// Vacio
				}
				if (part <= totalParts){
					// se anade EOF para que cuando el socket SSL lea la peticion del buffer sepa que ha llegado al final y no se quede en espera
					httpRequest.send("send=@"+part+"@"+totalParts+"idsession=" + idSession +"@EOF");
					//console.log("solicitarmos la parte "+part+" de "+ totalParts)
				}
			}
			
			/**
			 * Lee el resultado devuelto por el servicio, 'CANCEL' o empieza por 'SAF-', ejecutara el metodo
			 * de error, si es 'OK' o cualquier otra cosa (que se intepretara como el resultado en base 64)
			 * se ejecutara el metodo de exito. En este ultimo caso, se descifrara el resultado. 
			 * @param data Resultado obtenido.
			 */
			function successSelectCertServiceResponseFunction (data) {
				// No se ha obtenido respuesta o se notifica la cancelacion
				if (data == undefined || data == null || data == "CANCEL") {
					errorCode = ErrorCode.Functional.CANCELLED_OP.code;
					errorCallback("es.gob.afirma.core.AOCancelledOperationException", ErrorCode.Functional.CANCELLED_OP.message, errorCode);
					return;
				}

				// Si se obtiene otro mensaje de error, se ejecuta la funcion callback de error
				if (data.length > 7 && data.substring(0, 4).toLowerCase() == "err-" && data.indexOf(":=") != -1) {		
					if (data.substring(0, 7).toLowerCase() == "err-11:") { // Tipo de error asociado a la cancelacion de la operacion
						errorType = "es.gob.afirma.core.AOCancelledOperationException";
					} else {
						errorType = "java.lang.Exception";
					}

					// Se espera el formato "err-XX:= CODIGO - MENSAJE", donde CODIGO tiene exactamente 8 caracteres
					var errorCodeAndMessage = data.substring(data.indexOf(":=") + 2);
					if (errorCodeAndMessage.indexOf(" - ") != 8) {
						errorMessage = errorCodeAndMessage;
					}
					else {
						errorCode = errorCodeAndMessage.substring(0, 8)
						errorMessage = errorCodeAndMessage.substring(11);
					}
					errorCallback(errorType, errorMessage, errorCode);
					return;
				}
				
				// Se ha producido un error
				if (data.length > 4 && data.substring(0, 4) == "SAF_") {
					errorCallback("java.lang.Exception", data);
					return;
				}

				// Se ha producido un error y no se ha identificado el tipo
				if (data == "NULL") {
					errorCode = ErrorCode.Request.SOCKET_UNKNOWN_ERROR.code;
					errorCallback("java.lang.Exception", ErrorCode.Request.SOCKET_UNKNOWN_ERROR.message, errorCode);
					return;
				}

				successCallback(data.replace(/\-/g, "+").replace(/\_/g, "/"));
			}

			/**
			 * Lee el resultado devuelto por el servicio, 'CANCEL' o empieza por 'SAF-', ejecutara el metodo
			 * de error, si es 'OK' o cualquier otra cosa (que se intepretara como el resultado en base 64)
			 * se ejecutara el metodo de exito. En este ultimo caso, se descifrara el resultado. 
			 * @param data Resultado obtenido.
			 */
			function successServiceResponseFunction (data) {
				
				// No se ha obtenido respuesta o se notifica la cancelacion
				if (data == undefined || data == null || data == "CANCEL") {
					errorCode = ErrorCode.Functional.CANCELLED_OP.code;
					errorCallback("es.gob.afirma.core.AOCancelledOperationException", ErrorCode.Functional.CANCELLED_OP.message, errorCode);
					return;
				}
				
				// Si se obtiene otro mensaje de error, se ejecuta la funcion callback de error
				if (data.length > 7 && data.substring(0, 4).toLowerCase() == "err-" && data.indexOf(":=") != -1) {		
					var errorType;
					if (data.substring(0, 7).toLowerCase() == "err-11:") { // Tipo de error asociado a la cancelacion de la operacion
						errorType = "es.gob.afirma.core.AOCancelledOperationException";
					} else {
						errorType = "java.lang.Exception";
					}

					// Se espera el formato "err-XX:= CODIGO - MENSAJE", donde CODIGO tiene exactamente 8 caracteres
					var errorCodeAndMessage = data.substring(data.indexOf(":=") + 2);
					if (errorCodeAndMessage.indexOf(" - ") != 8) {
						errorMessage = errorCodeAndMessage;
					}
					else {
						errorCode = errorCodeAndMessage.substring(0, 8)
						errorMessage = errorCodeAndMessage.substring(11);
					}
					errorCallback(errorType, errorMessage, errorCode);
					return;
				}
				
				// Termina bien y no devuelve ningun resultado o es una operacion guardado
				if (data == "OK") {
					try {
						data = AfirmaUtils.parseJSONData(data);
					}
					catch (e) {}

					successCallback(data, null);
					return;
				}

				// Error de memoria
				if (data == "MEMORY_ERROR") {
					errorCallback("es.gob.afirma.core.OutOfMemoryError", ErrorCode.Request.SOCKET_MEMORY_ERROR.message, ErrorCode.Request.SOCKET_MEMORY_ERROR.code);
					return;
				}
				
				// Se ha producido un error
				if (data.length > 4 && data.substring(0, 4) == "SAF_") {
					errorCallback("java.lang.Exception", data);
					return;
				}

				// Se ha producido un error y no se ha identificado el tipo
				if (data == "NULL") {
					errorCode = ErrorCode.Request.SOCKET_UNKNOWN_ERROR.code;
					errorCallback("java.lang.Exception", ErrorCode.Request.SOCKET_UNKNOWN_ERROR.message, errorCode);
					return;
				}
				
				// Operacion guardado con exito
				if (data == "SAVE_OK") {
					if (successCallback) {
						successCallback(data);
					}
					return;
				}
								
				// Compruebo si se trata de una operacion de carga/multicarga (load).
				// El separador "|"  distingue los pares "filename-1:dataBase64-1|filename-2:dataBase64-2...", uno por cada archivo cargado.
				// Devolveremos un array en el que cada posicion sera uno de estos pares: "filename-n:dataBase64-n".
				// La funcion de callback realizara el tratamiento deseado,
				// pudiendo obtener cada dato del par teniendo en cuenta el
				// separador ":"
				if (data.indexOf(":") > 0) {
					
					var fileNamesDataBase64 = data.split("|");
					
					if (fileNamesDataBase64.length == 1) {
						
						var sepPos = fileNamesDataBase64[0].indexOf(":");
						var fileNameDataBase64 = fileNamesDataBase64[0];
						
						if (sepPos == -1) {
							fileName = Base64.decode(fileNameDataBase64, true);
						}
						else {
							fileName = fileNameDataBase64.substring(0, sepPos);
							dataB64 = fileNameDataBase64.substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/");
						}
						
						successCallback(fileName,dataB64);
						
						return;
						
					} else if (fileNamesDataBase64.length > 1 ) {
						
						var fileNameArray = new Array();
						var dataB64Array = new Array();
						
						for (i = 0; i < fileNamesDataBase64.length; i++) {
							var sepPos = fileNamesDataBase64[i].indexOf(":");
							
							if (sepPos == -1) {
								fileNameArray.push(fileNamesDataBase64[i]);
								dataB64Array.push("");
							}
							else {
								fileNameArray.push(fileNamesDataBase64[i].substring(0, sepPos));
								dataB64Array.push(fileNamesDataBase64[i].substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/"));
							}
						}
										
					}
					
					successCallback(fileNameArray, dataB64Array);
					
					return;
				}
				
				// Interpretamos el resultado como un base 64 y el certificado y los datos cifrados
				var signature;
				var certificate = null;
				var sepPos = data.indexOf("|");
				
				if (sepPos == -1) {
					signature = Base64.decode(data, true).replace(/\-/g, "+").replace(/\_/g, "/");
				}
				else {
					certificate = data.substring(0, sepPos).replace(/\-/g, "+").replace(/\_/g, "/");
					signature = data.substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/");
				}
				
				successCallback(signature, certificate);
			}
			
			function errorServiceResponseFunction(exception, message, errCode){
				errorCode = errCode.code;
				if (errorCallback) {
					errorCallback(exception, message, errorCode);
				}
			}
			
			function successBatchResponseFunction (data) {
				// No se ha obtenido respuesta o se notifica la cancelacion
				if (data == undefined || data == null || data == "CANCEL") {
					errorCode = ErrorCode.Functional.CANCELLED_OP.code;
					errorCallback("es.gob.afirma.core.AOCancelledOperationException", ErrorCode.Functional.CANCELLED_OP.message, errorCode);
					return;
				}
				
				// Si se obtiene otro mensaje de error, se ejecuta la funcion callback de error
				if (data.length > 7 && data.substring(0, 4).toLowerCase() == "err-" && data.indexOf(":=") != -1) {
					var errorType;
					if (data.substring(0, 7).toLowerCase() == "err-11:") { // Tipo de error asociado a la cancelacion de la operacion
						errorType = "es.gob.afirma.core.AOCancelledOperationException";
					} else {
						errorType = "java.lang.Exception";
					}

					// Se espera el formato "err-XX:= CODIGO - MENSAJE", donde CODIGO tiene exactamente 8 caracteres
					var errorCodeAndMessage = data.substring(data.indexOf(":=") + 2);
					if (errorCodeAndMessage.indexOf(" - ") != 8) {
						errorMessage = errorCodeAndMessage;
					}
					else {
						errorCode = errorCodeAndMessage.substring(0, 8)
						errorMessage = errorCodeAndMessage.substring(11);
					}
					errorCallback(errorType, errorMessage, errorCode);
					return;
				}
				
				// Se ha producido un error
				if (data.length > 4 && data.substring(0, 4) == "SAF_") {
					errorCallback("java.lang.Exception", data);
					return;
				}

				// Se ha producido un error y no se ha identificado el tipo
				if (data == "NULL") {
					errorCode = ErrorCode.Request.SOCKET_UNKNOWN_ERROR.code;
					errorCallback("java.lang.Exception",ErrorCode.Request.SOCKET_UNKNOWN_ERROR.message, errorCode);
					return;
				}
				
				// Si se nos ha devuelto el resultado y el certificado, se separan para
				// pasarselos a la funcion callback
				var result;
				var certificate = null;
				var sepPos = data.indexOf("|");
				if (sepPos == -1) {
					result = data;
				}
				else {
					result = data.substring(0, sepPos).replace(/\-/g, "+").replace(/\_/g, "/");
					certificate = data.substring(sepPos + 1).replace(/\-/g, "+").replace(/\_/g, "/");
				}
				
				try {
					result = AfirmaUtils.parseJSONData(result);
				}
				catch (e) {}
				
				successCallback(result, certificate);
			}
			
			/**
			 * Inicia el proceso de guardado de una firma.
			 */
			function saveDataToFile (dataB64, title, filename, extension, description, successCallbackSave, errorCallbackSave) {
				successCallback = successCallbackSave;
				errorCallback = errorCallbackSave;
				saveByService(dataB64, title, filename, extension, description);
			}

			function saveByService ( dataB64, title, filename, extension, description) {
				
				if (dataB64 == undefined || dataB64 == "") {
					dataB64 = null;
				}

				if (dataB64 != null && !isValidUrl(dataB64)) {
					dataB64 = dataB64.replace(/\+/g, "-").replace(/\//g, "_");
				}

				var data = generateDataToSave(dataB64, title, filename, extension, description);
				
				execAppIntent(buildUrl(data));
			}

			/**
			* Genera el objeto de datos para la operacion de guardar
			*/
			function generateDataToSave(dataB64, title, filename, extension, description) {
				var data = new Object();
				data.op = generateDataKeyValue ("op", "save");
				data.title = generateDataKeyValue ("title", title);
				data.filename = generateDataKeyValue ("filename", filename);
				data.extension = generateDataKeyValue ("exts", extension);
				data.description = generateDataKeyValue ("desc", description);
				data.dat = generateDataKeyValue ("dat",  dataB64 == "" ? null : dataB64);
				
				return data;
			}

			function generateDataKeyValue(key, value) {
				var data  = new Object();
				data.key = key;
				data.value = value;
				return data;
			}
			
			/**
			 * Convierte texto plano en texto base 64. El juego de caracteres sera el de la web.
			 */
			function getBase64FromText (plainText) {
				return plainText != null ? Base64.encode(plainText) : null;
			}

			/**
			 * Convierte texto base 64 en texto plano. El juego de caracteres de la cadena resultante
			 * sera la usada al codificar la cadena.
			 */
			function getTextFromBase64 (base64Text) {
				return base64Text != null ? Base64.decode(base64Text) : null;
			}

			
			/**
			 * Inicia el proceso de carga de un fichero.
			 * Implementada tambien en el applet Java de firma
			 * @param title Titulo de la ventana de dialogo
			 * @param extensions Extensiones permitidasg
			 * @param description Descripcion del tipo de archivo a cargar
			 * @param filePath Ruta del archivo por defecto
			 * @param successCallbackFunction Funcion de callback tras exito
			 * @param errorCallbackFunction Funcion de callback tras error
			 */
			function getFileNameContentBase64 (title, extensions, description, filePath, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				getLoadContentBase64ByService("load", title, extensions, description, filePath, false);
			}

			/**
			 * Inicia el proceso de carga de uno o varios ficheros.
			 * Implementada tambien en el applet Java de firma
			 * @param title Titulo de la ventana de dialogo
			 * @param extensions Extensiones permitidas
			 * @param description Descripcion del tipo de archivo a cargar
			 * @param filePath Ruta del archivo por defecto
			 * @param successCallbackFunction Funcion de callback tras exito
			 * @param errorCallbackFunction Funcion de callback tras error
			 */
			function getMultiFileNameContentBase64 (title, extensions, description, filePath, successCallbackFunction, errorCallbackFunction) {
				successCallback = successCallbackFunction;
				errorCallback = errorCallbackFunction;
				getLoadContentBase64ByService("load", title, extensions, description, filePath, true);
			}
			
			/**
			 * Realiza una operacion de carga de fichero comunicandose con la
			 * aplicacion nativa por socket.
			 * @param loadId Identificador de la operacion a realizar (load).
			 * @param title Titulo de la ventana de dialogo
			 * @param extensions Extensiones permitidas
			 * @param description Descripcion del tipo de archivo a cargar
			 * @param filePath Ruta del archivo por defecto
			 * @param multiload true si permite la seleccion de varios ficheros,
			 * false si solo se permite seleccionar un fichero.
			 */
			function getLoadContentBase64ByService (loadId, title, extensions, description, filePath, multiload) {
				
				var data = generateDataToLoad(loadId, title, extensions, description, filePath, multiload);
				
				execAppIntent(buildUrl(data));
			}
			
			/** 
			 * Funcion para la comprobacion de existencia del objeto. No hace nada.
			 * Implementada en el applet Java de firma.
			 */
			function echo () {
				return "Cliente JavaScript";
			}
			
			/**
			 * Recupera el mensaje de error asociado al ultimo error capturado.
			 * Implementada en el applet Java de firma.
			 */
			function getErrorMessage () {
				return errorMessage;
			}

			/**
			 * Recupera el tipo del ultimo error capturado.
			 * Implementada en el applet Java de firma.
			 */
			function getErrorType () {
				return errorType;
			}

			/**
			 * Recupera el codigo comleto del ultimo error capturado.
			 * Implementada en el applet Java de firma.
			 */
			function getErrorCode () {
				return errorCode;
			}
			
			/**
			 * Recupera el numero del codigo del ultimo error capturado.
			 * Implementada en el applet Java de firma.
			 */
			function getErrorCodeNumber () {
				return !!errorCode ? errorCode.substring(2) : null;
			}

			/* Metodos que publicamos del objeto AppAfirmaJSSocket */
			return {
				echo : echo,
				checkTime : checkTime,
				setKeyStore : setKeyStore,
				setPortRange : setPortRange,
				sign : sign,
				coSign : coSign,
				counterSign : counterSign,
				signBatchJSON : signBatchJSON,
				signBatchXML : signBatchXML,
				selectCertificate : selectCertificate,
				saveDataToFile : saveDataToFile,
				signAndSaveToFile : signAndSaveToFile,
				getFileNameContentBase64: getFileNameContentBase64,
				getMultiFileNameContentBase64 : getMultiFileNameContentBase64,
				getBase64FromText : getBase64FromText,
				getTextFromBase64 : getTextFromBase64,
				setStickySignatory : setStickySignatory,
				setLocale : setLocale,
				getErrorMessage : getErrorMessage,
				getErrorType : getErrorType,
				getErrorCode : getErrorCode,
				getErrorCodeNumber : getErrorCodeNumber	
			}
		});


		/**
		 * Cliente para la conexi&oacute;n con Autofirma a trav&eacute;s de un servidor intermedio.
		 */
		var AppAfirmaJSWebService = ( function (clientAddress, window, undefined) {

			var PROTOCOL_VERSION = 4;
			
			/* Longitud maxima que generalmente se permite a una URL. */
			var MAX_LONG_GENERAL_URL = 2000;
			
			/** Tiempo de espera entre intentos de obtener el resultado de la operacion. */
			var WAITING_CYCLE_MILLIS = Platform.isAndroid() || Platform.isIOS() ? 4000 : 3000;
			
			/** Numero de intentos maximo para obtener el resultado de la operacion sin respuesta
			 * de la aplicacion. */
			var NUM_MAX_ITERATIONS = Platform.isAndroid() || Platform.isIOS() ? 15 : 10;
			
			/** Indica si ya se ha detectado que la aplicacion no esta instalada  */
			var wrongInstallation = true;
			
			var OPERATION_BATCH = "batch";
						
			var OPERATION_SELECT_CERTIFICATE = "certificate";

			var OPERATION_SIGN = "sign";
			
			var currentOperation = OPERATION_SIGN;
			
			var innerOperationFunction;
			var innerOperationParams;
			
			/** Certificado en base 64 que se deve usar por defecto cuando la opcion stickySignatory
			 * este activada. */
			var stickyCertificate;

			var errorMessage = '';
			var errorType = '';
			var errorCode = '';
			var defaultKeyStore = null;
			var retrieverServletAddress = null;
			var storageServletAddress = null;

			if (clientAddress != undefined && clientAddress != null) {
				if (clientAddress.indexOf("://") != -1 && clientAddress.indexOf("/", clientAddress.indexOf("://") + 3) != -1) {
					var servletsBase = clientAddress.substring(0, clientAddress.indexOf("/", clientAddress.indexOf("://") + 3));
					retrieverServletAddress = servletsBase + "/afirma-signature-retriever/RetrieveService";
					storageServletAddress = servletsBase + "/afirma-signature-storage/StorageService";
				} else {
					retrieverServletAddress = clientAddress + "/afirma-signature-retriever/RetrieveService";
					storageServletAddress = clientAddress + "/afirma-signature-storage/StorageService";
				}
			} else {
				retrieverServletAddress = window.location.origin + "/afirma-signature-retriever/RetrieveService";
				storageServletAddress = window.location.origin + "/afirma-signature-storage/StorageService";
			}

			/** Indica si se tiene constancia de que el cliente de firma soporta los nuevos mecanismos de cifrado */
			var newCiphersSupported = false;

			/** Indica si el navegador soporta los nuevos mecanismos de cifrado avanzado. */
			function isSecureEnvironment() {
				return window.crypto && window.crypto.subtle && window.crypto.subtle.generateKey; 
			}
			
			/**
			 * Establece el almacen de certificados de que se debe utilizar por defecto.
			 */
			function setKeyStore (keystore) {
				defaultKeyStore = keystore;
			}
			
			/**
			 * Inicia el proceso de seleccion de certificado.
			 */
			function selectCertificate (extraParams, successCallback, errorCallback) {

				var parameters = {
					extraParams : extraParams
				};
				
				// Ejecutamos la operacion de seleccion de certificado
				processInnerOperation(innerSelectCertificate, parameters, successCallback, errorCallback);
			}
			
			function innerSelectCertificate(cipherConfig, parameters, successCallback, errorCallback) {
							
				// Registramos los datos de la operacion actual para gestionar la respuesta y
				// los reintentos
				currentOperation = OPERATION_SELECT_CERTIFICATE;
				innerOperationFunction = innerSelectCertificate;
				innerOperationParams = parameters;

				var opId = "selectcert";
				
				var params = new Array();
				if (!!defaultKeyStore) {		params[params.length] = {key:"ksb64", value:Base64.encode(defaultKeyStore)}; }
				
				configureExtraParams(params, parameters.extraParams);

				initProcess(opId, cipherConfig, params, successCallback, errorCallback);
			}
			
			/**
			 * Inicia el proceso de firma electronica.
			 */
			function sign (dataB64, algorithm, format, extraParams, successCallback, errorCallback) {
				signOperation("sign", dataB64, algorithm, format, extraParams, successCallback, errorCallback);
			}

			/**
			 * Inicia el proceso de cofirma de una firma electr&oacute;nica. 
			 */
			function coSign (signB64, algorithm, format, extraParams, successCallback, errorCallback) {
				signOperation("cosign", signB64, algorithm, format, extraParams, successCallback, errorCallback);
			}
			
			/**
			 * Inicia el proceso de contrafirma de una firma electr&oacute;nica.
			 */
			function counterSign (signB64, algorithm, format, extraParams, successCallback, errorCallback) {
				signOperation("countersign", signB64, algorithm, format, extraParams, successCallback, errorCallback);
			}
			
			/**
			 * Realiza una operacion de firma/multifirma.
			 * @param signId Identificador de la operacion a realizar (sign, cosign y countersign).
			 * @param dataB64 Datos o firma en base 64.
			 * @param algorithm Algoritmo de firma.
			 * @param format Formato de firma.
			 * @param extraParams Par&aacute;metros para la configuraci&oacute;n de la operaci&oacute;n.
			 * @param successCallback M&eacute;todo a ejecutar en caso de &eacute;xito.
			 * @param errorCallback M&eacute;todo a ejecutar en caso de error.
			 */
			function signOperation (signId, dataB64, algorithm, format, extraParams, successCallback, errorCallback) {
			
				var parameters = {
					signId : signId,
					dataB64 : dataB64,
					algorithm : algorithm,
					format : format,
					extraParams : extraParams
				};

				// Ejecutamos la operacion de firma/multifirma
				processInnerOperation(innerSignOperation, parameters, successCallback, errorCallback);
			}
			
			function innerSignOperation(cipherConfig, parameters, successCallback, errorCallback) {
			
				// Registramos los datos de la operacion actual para gestionar la respuesta y
				// los reintentos
				currentOperation = OPERATION_SIGN;
				innerOperationFunction = innerSignOperation;
				innerOperationParams = parameters;
				
				var dataB64 = parameters.dataB64;
				var algorithm = parameters.algorithm;
				var format = parameters.format;
				var extraParams = parameters.extraParams;

				if (!!dataB64 && !isValidUrl(dataB64)) {
					// Pasamos a URL SAFE y eliminamos saltos de carro para que no generen espacios codificados como 0x20
					// al codificarlos como XML si se tienen que enviar al servidor intermedio
					dataB64 = dataB64.replace(/\+/g, "-").replace(/\//g, "_").replace(/\n/g, "").replace(/\r/g, "");
				}
				
				var opId = parameters.signId;
				
				var params = new Array();
				if (!!defaultKeyStore) {				params[params.length] = {key:"ksb64", value:Base64.encode(defaultKeyStore)}; }
				if (!!format) {							params[params.length] = {key:"format", value:format}; }
				if (!!algorithm) {						params[params.length] = {key:"algorithm", value:algorithm}; }
				
				if (!!serviceTimeout != null 
					&& serviceTimeout != undefined
					&& serviceTimeout >= 0) {			params[params.length] = {key:"servicetimeout", value:serviceTimeout}; }

				configureExtraParams(params, extraParams);

				if (!!dataB64) {						params[params.length] = {key:"dat", value:dataB64}; }
			
				initProcess(opId, cipherConfig, params, successCallback, errorCallback);
			}
			
			/**
			 * Realiza una operacion de firma/multifirma y permite guardar el fichero a disco.
			 * @param signId Identificador de la operacion a realizar (sign, cosign y countersign).
			 * @param dataB64 Datos o firma en base 64.
			 * @param algorithm Algoritmo de firma.
			 * @param format Formato de firma.
			 * @param extraParams Par&aacute;metros para la configuraci&oacute;n de la operaci&oacute;n.
			 * @param outputFileName Nombre propuesto para el fichero a guardar.
			 * @param successCallback M&eacute;todo a ejecutar en caso de &eacute;xito.
			 * @param errorCallback M&eacute;todo a ejecutar en caso de error.
			 */
			function signAndSaveToFile (signId, dataB64, algorithm, format, extraParams, outputFileName, successCallback, errorCallback) {

				// Esta operacion no esta soportada por lo clientes Android e iOS
				if (Platform.isAndroid() || Platform.isIOS()) {
					errorType = "java.lang.UnsupportedOperationException";
					errorMessage = ErrorCode.Functional.SIGN_AND_SAVE_NOT_SUPPORTED.message;
					errorCode = ErrorCode.Functional.SIGN_AND_SAVE_NOT_SUPPORTED.code;
					if (!errorCallback) {
						throwException(errorType, ErrorCode.Functional.SIGN_AND_SAVE_NOT_SUPPORTED);
					} else {
						errorCallback(errorType, errorMessage, errorCode);
					}
					return;
				}

				var parameters = {
					signId : signId,
					dataB64 : dataB64,
					algorithm : algorithm,
					format : format,
					extraParams : extraParams,
					outputFileName : outputFileName
				};

				// Ejecutamos la operacion de firma/multifirma y guardado
				processInnerOperation(innerSignAndSaveFile, parameters, successCallback, errorCallback);
			}
			
			function innerSignAndSaveFile(cipherConfig, parameters, successCallback, errorCallback) {

				// Registramos los datos de la operacion actual para gestionar la respuesta y
				// los reintentos
				currentOperation = OPERATION_SIGN;
				innerOperationFunction = innerSignAndSaveFile;
				innerOperationParams = parameters;
				
				var signId = parameters.signId;
				var dataB64 = parameters.dataB64;
				var algorithm = parameters.algorithm;
				var format = parameters.format;
				var extraParams = parameters.extraParams;
				var outputFileName = parameters.outputFileName;
				
				if (!!dataB64 && !isValidUrl(dataB64)) {
					// Pasamos a URL SAFE y eliminamos saltos de carro para que no generen espacios codificados como 0x20
					// al codificarlos como XML si se tienen que enviar al servidor intermedio
					dataB64 = dataB64.replace(/\+/g, "-").replace(/\//g, "_").replace(/\n/g, "").replace(/\r/g, "");
				}
				
				var opId = "signandsave";
				
				var params = new Array();
				if (!!signId) {						params[params.length] = {key:"cop", value:signId}; }
				if (!!defaultKeyStore) {			params[params.length] = {key:"ksb64", value:Base64.encode(defaultKeyStore)}; }
				if (!!format) {						params[params.length] = {key:"format", value:format}; }
				if (!!algorithm) {					params[params.length] = {key:"algorithm", value:algorithm}; }
				if (!!outputFileName) {				params[params.length] = {key:"filename", value:outputFileName}; }
				
				if (serviceTimeout != null 
					&& serviceTimeout != undefined
					&& serviceTimeout >= 0) {		params[params.length] = {key:"servicetimeout", value:serviceTimeout}; }
				
				configureExtraParams(params, extraParams);
				
				if (!!dataB64) {					params[params.length] = {key:"dat", value:dataB64}; }
			
				initProcess(opId, cipherConfig, params, successCallback, errorCallback);
			}
			
			/**
			 * Ejecuta una operacion de firma de lote con XML.
			 */
			function signBatchXML (batchB64, batchPreSignerUrl, batchPostSignerUrl, extraParams, successCallback, errorCallback) {
				var parameters = {
					batchB64 : batchB64,
					batchPreSignerUrl : batchPreSignerUrl,
					batchPostSignerUrl : batchPostSignerUrl,
					extraParams : extraParams
				};

				// Ejecutamos la operacion de firma de lote XML
				processInnerOperation(innerSignBatchXML, parameters, successCallback, errorCallback);
			}

			function innerSignBatchXML(cipherConfig, parameters, successCallback, errorCallback) {

				// Registramos los datos de la operacion actual para gestionar la respuesta y
				// los reintentos
				currentOperation = OPERATION_BATCH;
				innerOperationFunction = innerSignBatchXML;
				innerOperationParams = parameters;

				var batchB64 = parameters.batchB64;
				var batchPreSignerUrl = parameters.batchPreSignerUrl;
				var batchPostSignerUrl = parameters.batchPostSignerUrl;
				var extraParams = parameters.extraParams;
				
				if (!!dataB64 && !isValidUrl(dataB64)) {
					// Pasamos a URL SAFE y eliminamos saltos de carro para que no generen espacios codificados como 0x20
					// al codificarlos como XML si se tienen que enviar al servidor intermedio
					dataB64 = dataB64.replace(/\+/g, "-").replace(/\//g, "_").replace(/\n/g, "").replace(/\r/g, "");
				}

				var opId = "batch";

				var params = new Array();
				if (!!defaultKeyStore) {				params[params.length] = {key:"ksb64", value:Base64.encode(defaultKeyStore)}; }
				if (!!batchPreSignerUrl) {				params[params.length] = {key:"batchpresignerurl", value:batchPreSignerUrl}; }				
				if (!!batchPostSignerUrl) {				params[params.length] = {key:"batchpostsignerurl", value:batchPostSignerUrl}; }

				if (serviceTimeout != null 
					&& serviceTimeout != undefined
					&& serviceTimeout >= 0) {			params[params.length] = {key:"servicetimeout", value:serviceTimeout}; }

				configureExtraParams(params, extraParams);

				params[params.length] = {key:"needcert", value:"true"}; 
				
				if (!!batchB64) {						params[params.length] = {key:"dat", value:batchB64}; }

				initProcess(opId, cipherConfig, params, successCallback, errorCallback);
			}
			
			/**
			 * Ejecuta una operacion de firma de lote JSON.
			 */
			function signBatchJSON (jsonRequestB64, batchPreSignerUrl, batchPostSignerUrl, certFilters, successCallback, errorCallback) {
				var parameters = {
					jsonRequestB64 : jsonRequestB64,
					batchPreSignerUrl : batchPreSignerUrl,
					batchPostSignerUrl : batchPostSignerUrl,
					certFilters : certFilters
				};

				// Ejecutamos la operacion de firma de lote JSON
				processInnerOperation(innerSignBatchJSON, parameters, successCallback, errorCallback);
			}

			function innerSignBatchJSON(cipherConfig, parameters, successCallback, errorCallback) {

				// Registramos los datos de la operacion actual para gestionar la respuesta y
				// los reintentos
				currentOperation = OPERATION_BATCH;
				innerOperationFunction = innerSignBatchJSON;
				innerOperationParams = parameters;

				var jsonRequestB64 = parameters.jsonRequestB64;
				var batchPreSignerUrl = parameters.batchPreSignerUrl;
				var batchPostSignerUrl = parameters.batchPostSignerUrl;
				var certFilters = parameters.certFilters;

				var opId = "batch";

				var params = new Array();
				if (!!defaultKeyStore) {					params[params.length] = {key:"ksb64", value:Base64.encode(defaultKeyStore)}; }
				if (!!batchPreSignerUrl) {					params[params.length] = {key:"batchpresignerurl", value:batchPreSignerUrl}; }				
				if (!!batchPostSignerUrl) {					params[params.length] = {key:"batchpostsignerurl", value:batchPostSignerUrl}; }
				if (!!localBatchProcess) {					params[params.length] = {key:"localBatchProcess", value:true}; }
				
				if (serviceTimeout != null 
					&& serviceTimeout != undefined
					&& serviceTimeout >= 0) {				params[params.length] = {key:"servicetimeout", value:serviceTimeout}; }
				
				configureExtraParams(params, certFilters);

				params[params.length] = {key:"needcert", value:true};
				params[params.length] = {key:"jsonbatch", value:true};
				
				if (!!jsonRequestB64) {						params[params.length] = {key:"dat", value:jsonRequestB64}; }

				initProcess(opId, cipherConfig, params, successCallback, errorCallback);
			}
			
			/**
			 * Guardado de datos en disco. Se realiza mediante la invocacion de una app nativa. 
			 */
			function saveDataToFile (dataB64, title, filename, extension, description, successCallback, errorCallback) {
				var parameters = {
					dataB64 : dataB64,
					title : title,
					filename : filename,
					extension : extension,
					description : description
				};

				// Ejecutamos la operacion de guardado
				processInnerOperation(innerSaveDataToFile, parameters, successCallback, errorCallback);
			}

			function innerSaveDataToFile(cipherConfig, parameters, successCallback, errorCallback) {

				// Registramos los datos de la operacion actual para gestionar la respuesta y
				// los reintentos
				innerOperationFunction = innerSaveDataToFile;
				innerOperationParams = parameters;
				
				var dataB64 = parameters.dataB64;
				var title = parameters.title;
				var filename = parameters.filename;
				var extension = parameters.extension;
				var description = parameters.description;
				
				var opId = "save";
				
				var params = new Array();
				if (!!title) {				params[params.length] = {key:"title", value:title}; }
				if (!!filename) {			params[params.length] = {key:"filename", value:filename}; }
				if (!!extension) {			params[params.length] = {key:"extension", value:extension}; }
				if (!!description) {		params[params.length] = {key:"description", value:description}; }
				if (!!dataB64) {			params[params.length] = {key:"dat", value:dataB64.replace(/\+/g, "-").replace(/\//g, "_")}; }

				initProcess(opId, cipherConfig, params, successCallback, errorCallback);
			}

			/**
			 * Carga de fichero de datos. No se encuentra implementada en este modo de comunicacion. 
			 */
			function getFileNameContentBase64 (title, extensions, description, filePath, successCallback, errorCallback) {
				errorType = "java.lang.UnsupportedOperationException";
				errorMessage = ErrorCode.Functional.UPLOAD_FILE_SERVER.message;
				errorCode = ErrorCode.Functional.UPLOAD_FILE_SERVER.code;
				if (!errorCallback) {
					throwException(errorType, ErrorCode.Functional.UPLOAD_FILE_SERVER);
				}
				else {
					errorCallback(errorType, errorMessage, errorCode);
				}
			}

			/**
			 * Carga de multiples ficheros de datos. No se encuentra implementada en este modo de comunicacion.
			 */
			function getMultiFileNameContentBase64  (title, extensions, description, filePath, successCallback, errorCallback) {
				errorType = "java.lang.UnsupportedOperationException";
				errorMessage = ErrorCode.Functional.UPLOAD_MULTIPLE_FILE_SERVER.message;
				errorCode = ErrorCode.Functional.UPLOAD_MULTIPLE_FILE_SERVER.code;
				if (!errorCallback) {
					throwException(errorType, ErrorCode.Functional.UPLOAD_MULTIPLE_FILE_SERVER);
				}
				else {
					errorCallback(errorType, errorMessage, errorCode);
				}
			}

			/** 
			 * Funcion para la comprobacion de existencia del objeto. No hace nada.
			 */
			function echo () {
				return "Cliente JavaScript";
			}

			/**
			 * Recupera el mensaje de error asociado al ultimo error capturado.
			 */
			function getErrorMessage () {
				return errorMessage;
			}

			/**
			 * Recupera el tipo del ultimo error capturado.
			 */
			function getErrorType () {
				return errorType;
			}

			/**
			 * Recupera el codigo completo del ultimo error capturado.
			 */
			function getErrorCode () {
				return errorCode;
			}
			
			/**
			 * Recupera el numero de codigo del ultimo error capturado.
			 */
			function getErrorCodeNumber () {
				return !!errorCode ? errorCode.substring(2) : null;
			}

			/**
			 * Establece las rutas de los servlets encargados de almacenar y recuperar las firmas de los dispositivos moviles.
			 */
			function setServlets (storageServlet,  retrieverServlet) {
				storageServletAddress = storageServlet;
				retrieverServletAddress = retrieverServlet;
			}

			/**
			 * Establece el error indicado como error interno y lanza una excepcion.
			 */
			function throwException (type, errCode) {
				errorType = type;
				errorMessage = errCode.message;
				errorCode = errCode.code;
				throw new Error();
			}

			/**
			 * Comprueba si una URL es demasiado larga para ser usada en una llamada
			 * GET en un Sistema/Navegador concreto.
			 */
			function isURLTooLong(url) {
				return url.length > MAX_LONG_GENERAL_URL;
			}
			
			function isHttpsAddress() {
				return window.location.protocol == "https:";
			}
			
			/* Genera un numero aleatorio para utilizar como clave de cifrado. */
			function generateDESCipherKey() {
				var random;
				if (typeof window.crypto != "undefined" && typeof window.crypto.getRandomValues != "undefined") {
					var randomInts = new Uint32Array(1);
					window.crypto.getRandomValues(randomInts);
					random = zeroFill(randomInts[0] % 100000000, 8);
				}
				else {
					random = zeroFill(Math.floor((AfirmaUtils.getRandom() + 1) % 100000000), 8);
				}

				return random;
			}
			
			/* Completa un numero con ceros a la izquierda. */
			function zeroFill(number, width) {
				width -= number.toString().length;
				if (width > 0) {
					return new Array(width + (/\./.test(number) ? 2 : 1)).join('0')
					+ number;
				}
				return number + "";
			}
			

			/**
			 * Ejecuta una de las operaciones del cliente a traves de servidor intermedio.
			 */
			function processInnerOperation(innerOperation, parameters, successCallback, errorCallback) {
				
				// Si no tenemos la URL de guardado o recuperacion, abortamos la operacion
				if (storageServletAddress == null || storageServletAddress == undefined) {
					throwException("java.lang.IllegalArgumentException", ErrorCode.Request.STORAGE_URL_NOT_FOUND);
					return;
				}
				if (retrieverServletAddress == null || retrieverServletAddress == undefined) {
					throwException("java.lang.IllegalArgumentException", ErrorCode.Request.RETRIEVE_URL_NOT_FOUND);
					return;
				}
				
				// Comprobamos si estamos en un entorno seguro desde el que podamos usar el cifrado avanzado
				if (isSecureEnvironment()) {
					executeWithAdvancedCipher(innerOperation, parameters, successCallback, errorCallback);
				}
				// Si la direccion no es HTTPS, sera eso por lo que no se tiene acceso a la CryptoAPI
				// y, antes de ejecutar la operacion, deberemos avisarlo para que los integradores lo
				// tengan en cuenta
				else if (!isHttpsAddress()) {
					// Si el dialogo estaba desactivado ejecutamos directamente
					if (!Dialog.showWarningDialog(WARNING_INSECURE_CONTEXT,
							function() { innerOperation(null, parameters, successCallback, errorCallback) })) {
						innerOperation(null, parameters, successCallback, errorCallback)
					}
				}
				// Si no se tiene acceso a la CryptoAPI por otro motivo, simplemente se usa el mecanismo antiguo
				else {
					innerOperation(null, parameters, successCallback, errorCallback);
				}
			}

			/**
			 * Ejecuta un metodo de operacion enviando los datos por servidor intermedio
			 * @param operationMethod Metodo de la operacion que debe ejecutar.
			 * @param operationParameters Parametro con toda la informacion para la ejecucion del metodo
			 * @param successCallback Funcion callback que debe ejecutarse en caso de exito.
			 * @param errorCallback Funcion callback que debe ejecutarse en caso de error.
			 */
			function executeWithAdvancedCipher(operationMethod, operationParameters, successCallback, errorCallback) {

				var c = window.crypto.subtle;

				c.generateKey(
					{
						name: "AES-GCM",
						length: 256
					},
					true,
					["encrypt", "decrypt"]
				)
				.then(function(cipherKey) {
					return c.exportKey("raw", cipherKey)
				})
				.then(function(exportedKey) {
					
					var keyB64 = bytesToBase64(new Uint8Array(exportedKey));
					
					var cipherJSON = {
					  algo: "AES-GCM",
					  key: 	keyB64,
					  legDes:	generateDESCipherKey()
					};

					operationMethod(cipherJSON, operationParameters, successCallback, errorCallback);
				});
			}

			/** Codifica la configuracion de cifrado para el envio. */
			function encodeCipherConfig(config) {
				var plainConfig = JSON.stringify(config);				
				return Base64.encode(plainConfig);
			}
			
			/** Completa la configuracion basica de la operacion y la inicia. */
			function initProcess (opId, cipherConfig, params, successCallback, errorCallback) {
				
				var idSession = AfirmaUtils.generateNewIdSession();
				var desKey = !!cipherConfig ? cipherConfig.legDes : generateDESCipherKey();
				var cipherConfigEncoded = !!cipherConfig ? encodeCipherConfig(cipherConfig) : null;
				var sourceName = !!appName ? appName : DOMAIN_NAME;
								
				params[params.length] = {key:"ver", value:PROTOCOL_VERSION};
				params[params.length] = {key:"op", value:opId};
				params[params.length] = {key:"id", value:idSession};
				params[params.length] = {key:"appname", value:sourceName};
				
				if (!!desKey) {					params[params.length] = {key:"key", value:desKey}; }
				if (!!cipherConfigEncoded) {	params[params.length] = {key:"cipher", value:cipherConfigEncoded}; }
				if (!!storageServletAddress) {	params[params.length] = {key:"stservlet", value:storageServletAddress}; }
				if (!showDialog) {				params[params.length] = {key:"dlgload", value:showDialog}; }	// Si no debemos mostrar el dialogo de carga, lo indicamos
				if (!Platform.isAndroid() && !Platform.isIOS()) {		params[params.length] = {key:"aw", value:"true"}; } // Espera activa

				var url = buildUrl(opId, params);

				// Si no hay configuracion de cifrado avanzada, componemos el objeto con la configuracion DES para
				// despues poder procesar el resultado
				if (!cipherConfig) {
					cipherConfig = { legDes : desKey };
				}

				// Si la URL es muy larga, realizamos un preproceso para que los datos se suban al
				// servidor y la aplicacion nativa los descargue, en lugar de pasarlos directamente 
				if (isURLTooLong(url)) {
					sendDataAndExecAppIntent(idSession, cipherConfig, storageServletAddress, retrieverServletAddress, opId, params, successCallback, errorCallback)
				}
				else {
					execAppIntent(url, idSession, cipherConfig, successCallback, errorCallback);
				}
			}
			
			/**
			 * Envia los datos al servidor intermedio y luego invoca a la
			 * aplicacion nativa para que los descargue y opere con ellos.
			 * @param idSession Identificador de la operacion con el que se espera recuperar el resultado.
			 * @param cipherConfig Configuracion para el cifrado y descifrado de los datos que se transmitan via servidor intermedio. Si no se indica, no se cifra/descifra.
			 * @param storageServletAddress URL del servlet que almacena.
			 * @param retrieverServletAddress URL del servlet que recupera.
			 * @param op Identificador del tipo de operacion (firma, cofirma, guardado,...).
			 * @param params Parametros de configuracion de la operacion.
			 * @param successCallback Funcion callback que debe ejecutarse en caso de exito.
			 * @param errorCallback Funcion callback que debe ejecutarse en caso de error.
			 */
			function sendDataAndExecAppIntent (idSession, cipherConfig, storageServletAddress, retrieverServletAddress, op, params, successCallback, errorCallback) {

				// Mostramos el dialogo de carga
				Dialog.showLoadingDialog();

				// Identificador del fichero (equivalente a un id de sesion) del que deben recuperarse los datos
				var fileId = AfirmaUtils.generateNewIdSession(); 

				// Subimos los datos al servidor intermedio
				var httpRequest = getHttpRequest();
				if (!httpRequest) {
					throwException("java.lang.Exception", ErrorCode.Internal.BROWSER_CANT_PREPROCESS);
				}
				httpRequest.open("POST", storageServletAddress, true);
				httpRequest.setRequestHeader("Content-type", "application/x-www-form-urlencoded");

				var errorOcurred = false;

				// Sacamos de los parametros el ID necesario para la respuesta				
				var responseId = "";
				for (var i = 0; i < params.length && !responseId; i++) {
					if (params[i].key == "id") {
						responseId = params[i].value;
					}
				}
				
				httpRequest.onreadystatechange = function () {
					if (httpRequest.readyState == 4) {
						 if (httpRequest.status == 200) {
							url = buildUrlWithoutData(op, fileId, responseId, retrieverServletAddress, storageServletAddress, cipherConfig);
							if (isURLTooLong(url)) {
								errorCode = ErrorCode.Request.TOO_LONG_URL.code;
								errorCallback("java.lang.IllegalArgumentException",ErrorCode.Request.TOO_LONG_URL.message, errorCode);
								return;
							}
							console.log("URL: " + url);
							execAppIntent(url, idSession, cipherConfig, successCallback, errorCallback);
						}
						else {
							errorOcurred = true;
							console.log("Error al enviar los datos al servidor intermedio. HTTP Status: " + httpRequest.status);
							errorCode = ErrorCode.Request.UPLOADING_TO_APP.code;
							var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_SERVICE,
									 function() { sendDataAndExecAppIntent(idSession, cipherConfig, storageServletAddress, retrieverServletAddress, op, params, successCallback, errorCallback) },
									 function() { errorCallback("java.lang.IOException", ErrorCode.Request.UPLOADING_TO_APP.message, errorCode);});
							if (!enabled) {
								errorCallback("java.lang.IOException", ErrorCode.Request.UPLOADING_TO_APP.message, errorCode);
							}
						}
					}
				}
				try {
					httpRequest.onerror = function(e) {	
						if (!errorOcurred) {
							console.log("Error al enviar los datos al servidor intermedio (HTTP Status: " + httpRequest.status + "): " + e.message);
							errorCode = ErrorCode.ThirdParty.UPLOADING_TO_SERVER.code;
							errorCallback("java.lang.IOException", ErrorCode.ThirdParty.UPLOADING_TO_SERVER.message, errorCode);
						}
					}
				}
				catch (e) {
					// Vacio
				}

				// Agregamos el indicador de version minima si es necesario
				if (minimumClientVersion) {
					params[params.length] = { key:"mcv", value:minimumClientVersion};
				}
	
				var dataB64 = buildXML(op, params);
				
				// Ciframos y enviamos los datos
				cipherAndSendData(dataB64, cipherConfig, fileId, httpRequest, errorCallback);
			}
			
			function cipherAndSendData(dataB64, cipherConfig, fileId, httpRequest, errorCallback) {
				
				var cipherConfigJson = cipherConfig;

				// Si se soporta el cifrado avanzado, se utiliza				
				if (newCiphersSupported) {
					var rawKey = base64ToBytes(cipherConfigJson.key);
								
				    window.crypto.subtle.importKey(
				        "raw",                // formato de la clave
				        rawKey,               // bytes de la clave
				        { name: "AES-GCM" },  // algoritmo
				        false,                // no exportable
				        ["encrypt"]           // usos permitidos
				    ).then(function (cryptoKey) {
						var iv = window.crypto.getRandomValues(new Uint8Array(12));
					    var encoded = base64ToBytes(dataB64);
					
					    return window.crypto.subtle.encrypt(
					        {
					            name: "AES-GCM",
					            iv: iv,
					            tagLength: 128
					        },
					        cryptoKey,
					        encoded
					    ).then(function (ciphered) {
							var cipheredWithIv = new Uint8Array(iv.length + ciphered.byteLength);
							cipheredWithIv.set(iv, 0);
							cipheredWithIv.set(new Uint8Array(ciphered), iv.length);
							return cipheredWithIv.buffer;
						});
					}).then(function (ciphered) {
						let cipheredDataB64 = arrayBufferToBase64(ciphered);
						sendData(cipheredDataB64, fileId, httpRequest, errorCallback);
					}).catch(function(error) {
						console.log("Error al hacer el cifrado avanzado de los datos para la subida al servidor: " + error);
						errorCode = ErrorCode.Internal.CIPHERING_ERROR.code;
						errorCallback("java.lang.Exception", ErrorCode.Internal.CIPHERING_ERROR.message, errorCode);
					});
				}
				// Si no se soporta el cifrado avanzado, usamos el comun
				else {
					let cipheredDataB64 = cipherDES(dataB64, cipherConfig.legDes);
					sendData(cipheredDataB64, fileId, httpRequest, errorCallback);
				}
			}
			
			function sendData(dataB64, fileId, httpRequest, errorCallback) {
				
				var requestData =
					"op=put&v=1_0&id=" + fileId + "&dat="				
					+ dataB64.replace(/\+/g, "-").replace(/\//g, "_");;				

				try {
					httpRequest.send(requestData);
				}
				catch(e) {
					errorCode = ErrorCode.Communication.CANT_CONNECT_SERVER.code;
					errorCallback("java.lang.IOException", ErrorCode.Communication.CANT_CONNECT_SERVER.message, errorCode);	
				}
			}
			
			/**
			 * Invoca un Intent con la operacion seleccionada, la configuraci\u00F3n establecida y las campos del
			 * formulario pasados como parametros. Si se define un callback para tratar el caso de exito o error de
			 * la operacion, se intentara descargar el resultado devuelto por la app del servidor intermedio de
			 * comunicacion. 
			 *
			 * @param intentURL URL para la invocacion del Cliente JavaScript
			 * @param idSession Identificador de la sesi\u00F3n para la recuperaci\u00F3n del resultado.
			 * @param decipherConfig Configuracion para el descifrado.
			 * @param successCallback Actuaci\u00F3n a realizar cuando se recupera el resultado de la operaci&oacute;n.
			 * @param errorCallback Actuaci\u00F3n a realizar cuando ocurre un error al recuperar el resultado.
			 */
			execAppIntent = function (intentURL, idSession, decipherConfig, successCallback, errorCallback) {

				// Mostramos el dialogo de carga
				Dialog.showLoadingDialog();

				wrongInstallation = false;

				// Invocamos al cliente de firma
				openUrl(intentURL);

				// Preguntamos repetidamente por el resultado
				if (!!idSession) {
					getStoredFileFromServlet(idSession, retrieverServletAddress, decipherConfig, innerOperationFunction, innerOperationParams, successCallback, errorCallback);
				}
			}

			/**
			 * Construye una URL para la invocacion de Autofirma nativo.
			 * @param op Funcion a invocar en el Autofirma nativo.
			 * @param params Parametros para la configuracion de la operacion.
			 */
			function buildUrl (op, params) {

				var urlParams = "jvc=" + VERSION_CODE;
				if (minimumClientVersion) {
					urlParams += "&mcv=" + encodeURIComponent(minimumClientVersion);
				}
				
				if (params != null && params != undefined) {
					for (var i = 0; i < params.length; i++) {
						if (params[i].value != null && params[i].value != "null") {
							urlParams += '&' + params[i].key + '=' + encodeURIComponent(params[i].value); 
						}
					}
				}

				// En el caso de Chrome en Android, construimos la URL en forma de Intent
				var url;
				if (Platform.isChrome() && Platform.isAndroid()) {
					url = 'intent://' + op + '?' + urlParams + "#Intent;scheme=afirma;package=es.gob.afirma;end";
				}
				else {
					url = 'afirma://' + op + '?' + urlParams;
				}
				return url;
			}

			/**
			 * Construye un XML con lo valores del array de parametros proporcionado.
			 * @param op Operacion que configuramos
			 * @param params Array con los parametros del array. 
			 * @returns XML.
			 */
			function buildXML (op, params) {
				op = (op == null ? "op" : op);
				var xml = '<' + op +'>';
				if (params != null) {
					for (var i = 0; i < params.length; i++) {
						xml += '<e k="' + params[i].key + '" v="' + params[i].value + '"/>';
					}
				}
				return Base64.encode(xml + '</' + op + '>');
			}

			/**
			 * Crea una URL a partir de los parametros introducidos para la invocaci&oacute;n de
			 * una app nativa para que descargue la configuracion de la operaci&oacute;n a realizar.
			 * @param op Codigo de la operacion a la que tiene que invocar la URL.
			 * @param fileId Identificador para la descarga.
			 * @param responseId Identificador de la respuesta.
			 * @param rtServlet Servlet para la descarga de la configuraci&oacute;n.
			 * @param stServlet Servlet para la subida de la configuraci&oacute;n.
			 * @param cipherConfig Configuracion para el descifrado. Si no se indica, no se descifra.
			 * @returns URL para la llamada a la app con los datos necesarios para que descargue
			 * la configuraci&oacute;n de la operaci&oacute;n a realizar.
			 */
			function buildUrlWithoutData (op, fileId, responseId, rtServlet, stServlet, cipherConfig) {
				var j = 0;
				var newParams = new Array();
				newParams[j++] = {key:"fileid", value:fileId};
				newParams[j++] = {key:"rid", value:responseId};
				if (rtServlet != null || rtServlet != undefined) {
					newParams[j++] = {key:"rtservlet", value:rtServlet};
				}
				if (stServlet != null || stServlet != undefined) {
					newParams[j++] = {key:"stservlet", value:stServlet};
				}
				
				if (!!cipherConfig) {
					if (!!cipherConfig.legDes) {
						newParams[j++] = {key:"key", value:cipherConfig.legDes};
					}
					if (!!cipherConfig.algo && cipherConfig.algo != "DES") {
						newParams[j++] = {key:"cipher", value:encodeCipherConfig(cipherConfig)};
					}
				}
				return buildUrl(op, newParams);
			};

			/**
			 * Ejecuta el metodo de error si el html recuperado es tal o el metodo de exito si no lo es,
			 * en cuyo caso previamente descifrara el resultado. Si el valor recuperado no es ni el
			 * de exito ni el de error, indicara si se debe seguir esperando por un resultado. En caso
			 * de indicar false, no se esperara mas; en caso de true, se seguira con la espera; y si se
			 * de vuelve "reset" se debera reiniciar la espera.
			 * @param html Resultado obtenido.
			 * @param cipherConfig Configuracion para el descifrado del resultado si no es un error.
			 * @param successCallback Metodo a ejecutar en caso de exito.
			 * @param errorCallback Metodo a ejecutar en caso de error.
			 * @returns Devuelve true si se ha fallado pero se puede volver a reintentar, false en caso de
			 * error determinante o exito.
			 */
			function successResponseFunction (html, cipherConfig, successCallback, errorCallback) {
				
				// Si se obtiene el mensaje de  error de que el identificador no existe, seguimos intentandolo
				if (html.substring(0, 6).toLowerCase() == "err-06") {
					return true;
				}

				// Cerramos el dialogo de espera al obtener una respuesta definitiva
				Dialog.disposeSupportDialog();

				// Si se obtiene el mensaje de espera, es que el cliente se ha levantado y ha iniciado el proceso.
				// Siempre que obtengamos este resultado, deberemos reiniciar el tiempo de espera, ya que la aplicacion
				// sigue activa y nos pide mas tiempo
				if (html.substring(0, 5).toLowerCase() == "#wait") {
					return "reset";
				}
				
				// Si se obtiene otro mensaje de error, se deja de intentar y se ejecuta la funcion callback de error
				if (html.substring(0, 4).toLowerCase() == "err-" && html.indexOf(":=") != -1) {
					var errorType;		
					if (html.substring(0, 7).toLowerCase() == "err-11:") { // Tipo de error asociado a la cancelacion de la operacion
						errorType = "es.gob.afirma.core.AOCancelledOperationException";
					} else {
						errorType = "java.lang.Exception";
					}

					var errorCodeAndMessage = html.substring(html.indexOf(":=") + 2);
					// Se comprueba si la respuesta viene de modo codigo-mensaje o no
					if(errorCodeAndMessage.indexOf(" - ") != -1) {
						var splitCode = errorCodeAndMessage.substring(0, errorCodeAndMessage.indexOf(" - "));
						if (splitCode.length == 8) {
							errorCode = splitCode;
							errorMessage = errorCodeAndMessage.substring(errorCodeAndMessage.indexOf(" - ") + 3);
						} else {
							errorMessage = errorCodeAndMessage;
						}								
					} else {
						errorMessage = errorCodeAndMessage;
					}
					if (!!errorCallback) {
						errorCallback(errorType, errorMessage, errorCode);
					}
					return false;
				}
				
				// Se ha cancelado la operacion
				if (html == "CANCEL" || html == "CANCEL\r\n" || html == "CANCEL\n") {
					if (!!errorCallback) {
						errorCallback("es.gob.afirma.core.AOCancelledOperationException", ErrorCode.Functional.CANCELLED_OP.message, ErrorCode.Functional.CANCELLED_OP.code);
					}
					return false;
				}
				
				// La operacion ha finalizado correctamene (Funcion de guardado)
				if (html == "OK" || html == "OK\r\n" || html == "OK\n") {
					if (!!successCallback) {
						successCallback();
					}
					return false;
				}
				
				// Se ha producido un error
				if (html.length > 4 && html.substring(0, 4) == "SAF_") {
					if (!!errorCallback) {
						errorCallback("java.lang.Exception", html);
					}
					return false;
				}
				

				// Llegados a este punto sabemos que hemos obtenido un resultado correcto que hay
				// que procesar. Los distintos valores del resultado se separan con una tuberia
				// ('|'). Si se definio una clave de cifrado, consideramos que cada uno de los
				// datos se han cifrado de forma independiente
				
				var datas = new Array();
				var sepPos1 = 0;
				var sepPos2 = html.indexOf('|');
				if (sepPos2 == -1) {
					datas.push(html);
				} else {
					do {
						datas.push(html.substring(sepPos1, sepPos2));
						sepPos1 = sepPos2 + 1;
						sepPos2 = html.indexOf('|', sepPos1);
					} while (sepPos2 != -1);
					datas.push(html.substring(sepPos1));
				}
				
				// Si tenemos disponible los mecanismos de los entornos seguros, usamos el descifrado avanzado
				// de forma asincrona y finalizamos
				if (isSecureEnvironment() && !!cipherConfig) {
					try {
						advDecipherDatasAndProcessResultAsync(datas, cipherConfig, successCallback, errorCallback);
						return;					
					} catch (e) {
						console.log("El cliente de firma no uso el cifrado avanzado, se usara el corriente");
					}
				}
				
				// Si el cifrado avanzado no estaba disponible o fallo, usamos el descifrado corriente
				if (!!cipherConfig) {
				 	datas = decipherDES(datas, cipherConfig.legDes);
				}
				processSuccessResult(datas, successCallback);
			}
			
			function processSuccessResult (datas, successCallback) {
				
				// Si no se obtuvo un error ni hemos recibido ninguno de los resultados anteriores,
				// procesamos el resultado segun el tipo de operacion:
				//  - Si es una firma; se recibira la firma, el certificado + la firma, o el certificado + firma + datos extra.
				//  - Si es una seleccion de certificado; solo se recibira el certificado.
				//  - Si es una firma de lote; se recibira el resultado del lote, o el resultado del lote + certificado.
				
				// Procesamos el resultado de la firma de lote
				if (currentOperation == OPERATION_BATCH) {
					var result;
					var certificate = null;
					
					// En caso de recibir un unico parametro, este sera la firma en el caso de las operaciones de firma y el
					// certificado cuando se pidio seleccionar uno 
					result = fromBase64UrlSaveToBase64(datas[0]);
					if (datas.length > 1) {
						certificate = fromBase64UrlSaveToBase64(datas[1]);
					}
												
					// Guardamos el certificado si corresponde
					if (!!stickySignatory) {
						if (!!certificate) {
							stickyCertificate = certificate;
						}
					}
					else {
						stickyCertificate = null;
					}
					
					// Si era una operacion de firma de lote JSON, compone el resultado,
					// si era un lote XML, fallara y devolvera el mismo valor
					try {
						result = AfirmaUtils.parseJSONData(result);
					}
					catch (e) {}
					
					if (!!successCallback) {
						successCallback(result, certificate);
					}
					return false;
				}
				// Procesamos el resultado de la seleccion de certificado
				else if (currentOperation == OPERATION_SELECT_CERTIFICATE) {
					var certificate = fromBase64UrlSaveToBase64(datas[0]);

					// Guardamos el certificado si corresponde
					stickyCertificate = !!stickySignatory ? certificate : null;
 					
					if (!!successCallback) {
						successCallback(certificate);
					}
					return false;
				}
				
				// Procesamos suponiendo que la operacion se corresponde con una firma  
				var signature;
				var certificate = null;
				var extraInfo = null;

				// En caso de recibir un unico parametro, este sera la firma en el caso de las operaciones de firma y el
				// certificado cuando se pidio seleccionar uno 
				if (datas.length == 1) {
					signature = fromBase64UrlSaveToBase64(datas[0]);
				}
				else if (datas.length == 2) {
					certificate = fromBase64UrlSaveToBase64(datas[0]);
					signature = fromBase64UrlSaveToBase64(datas[1]);
				}
				else {
					certificate = fromBase64UrlSaveToBase64(datas[0]);
					signature = fromBase64UrlSaveToBase64(datas[1]);
					extraInfo = Base64.decode(fromBase64UrlSaveToBase64(datas[2]));
				}

				if (!!stickySignatory) {
					if (!!certificate) {
						stickyCertificate = certificate;
					}
				}
				else {
					stickyCertificate = null;
				}
				
				if (!!successCallback) {
					successCallback(signature, certificate, extraInfo);
				}
			}
			
			function advDecipherDatasAndProcessResultAsync(cipheredDatas, decipherConfig, successCallback, errorCallback) {

				var config = decipherConfig;
				
				var key = base64ToBytes(config.key);
				
				var decipheredDatas = new Array();
				
				decipherDataAndProcessResult(cipheredDatas, decipheredDatas, key, successCallback, errorCallback);
			}
			
			function decipherDataAndProcessResult(cipheredDatas, decipheredDatas, key, successCallback, errorCallback) {
	
				// Procesamos el siguiente dato sin descifrar
				var cipheredDataB64 = cipheredDatas[decipheredDatas.length];
				
				var ciphered = base64ToBytes(fromBase64UrlSaveToBase64(cipheredDataB64));
				var iv = ciphered.slice(0, 12);
				var encryptedData = ciphered.slice(12);
				var c = window.crypto.subtle;

				c.importKey(
					"raw",
					key,
					{
						name: "AES-GCM"
					},
					false,
					["encrypt", "decrypt"]
				).then(function(cryptoKey) {
					return c.decrypt(
						{
							name: "AES-GCM",
							iv: iv,
							tagLength: 128
						},
						cryptoKey,
						encryptedData
					);
				}).then(function(deciphered) {
					decipheredDatas.push(arrayBufferToBase64(deciphered));
					// Indicamos que el cliente de firma soporta el cifrado avanzado
					newCiphersSupported = true;
					// Si hemos descifrado ya todos los datos, procesamos la respuesta; si no, seguimos decifrando
					if (cipheredDatas.length == decipheredDatas.length) {
						processSuccessResult(decipheredDatas, successCallback);
					}
					else {
						decipherDataAndProcessResult(cipheredDatas, decipheredDatas, key, successCallback, errorCallback);
					}
				}).catch(function(error) {
					console.log("Error en el descifrado de la respuesta: " + error);
					errorCode = ErrorCode.Internal.DECIPHERING_ERROR.code;
					errorCallback("java.lang.Exception", ErrorCode.Internal.DECIPHERING_ERROR.message, errorCode);
				 });
			}
			
			function errorResponseFunction (type, message, errorCallback, errCode) {
				
				// Cerramos el dialogo de espera al obtener el error
				Dialog.disposeSupportDialog();

				errorType = (type != null && type.length > 0) ?
						type : "java.lang.Exception";
				errorMessage = (message != null && message.length > 0) ?
						message : "No se ha podido extablecer la comunicaci\u00F3n entre la aplicaci\u00F3n de firma y la p\u00E1gina web";
				errorCode = errCode;
				if (!!errorCallback) {
					errorCallback(errorType, errorMessage, errorCode);
				}
			}
			
			/**
			 * Establece en los parametros de la operacion las claves y valores necesarios para permitir/simular el
			 * cacheo del certificado.
			 */
			function configureExtraParams(params, extraParams) {
				if (stickySignatory) {
					// Movil: Se cachea el PIN dentro de la instancia de Autofirma App
					if (Platform.isIOS() || Platform.isAndroid()) {
						params[params.length] = {key:"sticky", value:stickySignatory};
						if (resetStickySignatory) {
							params[params.length] = {key:"resetsticky", value:resetStickySignatory};
						}
					}
					// PC: Se crea un filtro que selecciona el certificado
					else if (!resetStickySignatory && !!stickyCertificate) {
						extraParams = addSignatoryCertificateToExtraParams(stickyCertificate, extraParams);
					}
				}
				if (!!extraParams) {	params[params.length] = {key:"properties", value:Base64.encode(extraParams)}; }
			}
			
			/** Agrega a los extraParams un filtro de seleccion de certificado concreto. */
			function addSignatoryCertificateToExtraParams(certificate, params) {

				// Obtenemos un listado con los parametros
				var paramsList = split(params, "\n");

				// Creamos un nuevo listado omitiendo los filtros
				var newParamsList = [];
				for (var i = 0; i < paramsList.length; i++) {
					if (!!paramsList[i] && !checkParamIsFilter(paramsList[i])) {
						newParamsList.push(paramsList[i]);
					}
				}
				
				// Agregamos al listado el nuevo filtro
				newParamsList.push("filters=encodedcert:" + certificate);
				newParamsList.push("headless=true");
				
				// Componemos la cadera con los parametros
				var newParams = "";
				if (newParamsList.length > 0) {
					newParams = newParamsList[0];
					for (var i = 1; i < newParamsList.length; i++) {
						newParams += "\n" + newParamsList[i];
					}
				}
				
				return newParams;
			}
			
			/** Comprueba si un parametro es un filtro. */
			function checkParamIsFilter(param) {
				return	param.indexOf("filters=") == 0 ||
						param.indexOf("filter=") == 0 ||
						param.indexOf("filters.") == 0 ||
						param.indexOf("headless=") == 0;
			}
			
			/** Compone un array con las subcadenas de un texto separadas por una cadena separadora. */
			function split(text, sep) {
				var textArray = [];
				if (!!text) {
					var idx1 = 0;
					var idx2;
					while ((idx2 = text.indexOf(sep, idx1)) != -1) {
						textArray.push(text.substring(idx1, idx2));
						idx1 = idx2 + 1;
					}
					textArray.push(text.substring(idx1));
				}
				
				return textArray;
			}
			
			var iterations = 0;

			function getStoredFileFromServlet (idDocument, servletAddress, decipherConfig, operationFunction, operationParams, successCallback, errorCallback) {

				var httpRequest = getHttpRequest();
				if (!httpRequest) {
					throwException("java.lang.Exception", ErrorCode.Internal.BROWSER_CANT_RECOVER_RESULT);
				}

				iterations = 0;
				setTimeout(retrieveRequest, WAITING_CYCLE_MILLIS, httpRequest, servletAddress, "op=get&v=1_0&id=" + idDocument + "&it=0", decipherConfig, operationFunction, operationParams, false, successCallback, errorCallback);
			}

			function retrieveRequest(httpRequest, url, params, cipherConfig, operationFunction, operationParams, afirmaConnected, successCallback, errorCallback) {

				if (wrongInstallation) {
					var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_AFIRMA,
																	function() {operationFunction(cipherConfig, operationParams, successCallback, errorCallback) },
																	function (){errorResponseFunction("es.gob.afirma.standalone.ApplicationNotFoundException", ErrorCode.Request.WEBSERVER_INVOICE_APP.message, errorCallback, ErrorCode.Request.WEBSERVER_INVOICE_APP.code);});
					if (!enabled) {
						errorResponseFunction("es.gob.afirma.standalone.ApplicationNotFoundException", ErrorCode.Request.WEBSERVER_INVOICE_APP.message, errorCallback, ErrorCode.Request.WEBSERVER_INVOICE_APP.code);
					}
					return;
				}
							
				// Contamos la nueva llamada al servidor
				if (iterations > NUM_MAX_ITERATIONS) {
					if(!!afirmaConnected) {
						var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_SERVICE,
																		function() {operationFunction(cipherConfig, operationParams, successCallback, errorCallback)},
																		function() {errorResponseFunction("java.util.concurrent.TimeoutException", ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.message, errorCallback, ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.code);});
						if (!enabled) {
							errorResponseFunction("java.util.concurrent.TimeoutException", ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.message, errorCallback, ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.code);
						}
					} else {
						var errorType;
						if (!!isCompatibleProcedure) {
							errorType = ERROR_CONNECTING_AFIRMA;
						} else {
							errorType = ERROR_CONNECTING_SERVICE;
						}
						var enabled = Dialog.showErrorDialog(errorType,
																	function() {operationFunction(cipherConfig, operationParams, successCallback, errorCallback)},
																	function (){errorCallback("java.lang.IOException", ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.message, ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.code);});
						if(!enabled) {
							errorResponseFunction("java.util.concurrent.TimeoutException", ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.message, errorCallback, ErrorCode.Request.WEBSERVER_INVOICE_APP_TIMEOUT.code);
						}
					}
					return;
				}
				iterations++;

				httpRequest.onreadystatechange = function() {
					if (httpRequest.readyState == 4) {
						if (httpRequest.status == 200) {
							var needContinue = successResponseFunction(httpRequest.responseText, cipherConfig, successCallback, errorCallback);
							if (needContinue) {
								// En caso de que la respuesta sea "reset", se reinicia la espera
								var oldIterations = iterations-1;
								if (needContinue == "reset") {
									iterations = 0;
									afirmaConnected = true;
								}
								setTimeout(retrieveRequest, WAITING_CYCLE_MILLIS, httpRequest, url, params.replace("&it=" + oldIterations, "&it=" + iterations), cipherConfig, operationFunction, operationParams, afirmaConnected, successCallback, errorCallback);
							}
						}
						// En iOS, a veces, despues de abrirse Autofirma, la primera llamada al metodo de recuperacion
						// del servidor intermedio llega con status 0. En lugar de ententer este estado como un error,
						// proseguimos intentandolo hasta obtener un respuesta correcta o agotar los intentos 
						else if (httpRequest.status == 0) {
							var oldIterations = iterations-1;
							setTimeout(retrieveRequest, WAITING_CYCLE_MILLIS, httpRequest, url, params.replace("&it=" + oldIterations, "&it=" + iterations), cipherConfig, operationFunction, operationParams, afirmaConnected, successCallback, errorCallback);
						}
						else {
							var enabled = Dialog.showErrorDialog(ERROR_CONNECTING_SERVICE,
																			function() {operationFunction(cipherConfig, operationParams, successCallback, errorCallback)},
																			function() {errorResponseFunction("java.lang.IOException", ErrorCode.Request.WEBSERVER_ERROR_CONNECTING_SERVICE.message + " (Status: " + httpRequest.status + ")", errorCallback, ErrorCode.Request.WEBSERVER_ERROR_CONNECTING_SERVICE.code);});
							if (!enabled) {
								errorResponseFunction("java.lang.IOException", ErrorCode.Request.WEBSERVER_ERROR_CONNECTING_SERVICE.message + " (Status: " + httpRequest.status + ")", errorCallback, ErrorCode.Request.WEBSERVER_ERROR_CONNECTING_SERVICE.code);
							}
						}
					}
				}

				httpRequest.open("POST", url, true);
				httpRequest.setRequestHeader("Content-type","application/x-www-form-urlencoded");
				
				try {
					httpRequest.send(params);
				}
				catch(e) {
					// Error en la llamada para al recuperacion del resultado. No lo encuentra o problema
					// de tipo cross-domain
					errorResponseFunction("java.lang.IOException", ErrorCode.Communication.WEBSERVER_NETWORK_ERROR.message, errorCallback, ErrorCode.Communication.WEBSERVER_NETWORK_ERROR.code);
					return;
				}
			}
							
			/**
			 * Realiza un descifrado DES compatible con Java (Algoritmo DES, modo CBC, sin Padding).
			 * Recibe en base 64 la cadena de texto cifrado antecedido por el padding anadido manualmente
			 * a los datos para permitir el cifrado DES (separado por un punto ('.')), ademas de la clave
			 * para descifrar y, opcionalmente, un booleano que indica si se trata de un cifrado intermedio
			 * devuelto por la aplicacion, lo que permite reajustar el padding.
			 * Como resultado devuelve la cadena de texto descifrada en base 64.
			 */
			function decipherDES(cipheredDatas, key) {
				
				var datas = new Array();
				do {
					var cipheredData = cipheredDatas[datas.length];
					var dotPos = cipheredData.indexOf('.');
					var padding = cipheredData.substring(0, dotPos);
					
					var intermediate = datas.length < cipheredDatas.length - 1
					
					var deciphered = Cipher.des(key, Cipher.base64ToString(fromBase64UrlSaveToBase64(cipheredData.substring(dotPos + 1))), 0, 0, null);
					var decipheredB64 = Cipher.stringToBase64(deciphered.substring(0, deciphered.length - parseInt(padding) - (intermediate ? 0 : 8)));
					datas.push(decipheredB64);
				} while (datas.length < cipheredDatas.length);

				return datas;	
			}
			
			/**
			 * Realiza un cifrado DES compatible con Java (Algoritmo DES, modo CBC, sin Padding).
			 * @param dataB64 Cadena de texto base 64.
			 * @param key Clave de cifrado.
			 * @return Base 64 cifrado.
			 */
			function cipherDES(dataB64, key) {

				var data = Cipher.base64ToString(fromBase64UrlSaveToBase64(dataB64));
				var padding = (8 - (data.length % 8)) % 8;

				// Los datos cifrados los pasamos a base 64 y, antes de devolverlos le anteponemos el padding que
				// le habra agregado el metodo de cifrado separados por un punto ('.').
				return padding  + "." + Cipher.stringToBase64(Cipher.des(key, data, 1, 0, null)).replace(/\+/g, "-").replace(/\//g, "_");
			}
						
			function bytesToBase64(bytes) {
			  var binString = Array.from(bytes, function (byte) {
				return String.fromCodePoint(byte);
			  }).join("");
			  return btoa(binString);
			}
			
			function base64ToBytes(base64) {
			  var binString = atob(base64);
			  return Uint8Array.from(binString, function (m) { return m.codePointAt(0)});
			}
			
			function arrayBufferToBase64(buffer) {
			    let binary = '';
			    let bytes = new Uint8Array(buffer);
			    let len = bytes.byteLength;
			    for (let i = 0; i < len; i++) {
			        binary += String.fromCharCode(bytes[i]);
			    }
			    return btoa(binary);
			}
			
			/**
			 * Convierte de Base64 URL Save a Base64 normal.
			 */
			function fromBase64UrlSaveToBase64(base64UrlSave) {
				if (!base64UrlSave) {
					return base64UrlSave;
				}
				return base64UrlSave.replace(/\-/g, "+").replace(/\_/g, "/");
			}
			
			/* Metodos que publicamos del objeto AppAfirmaJSWebService */
			return {
				echo : echo,
				setKeyStore : setKeyStore,
				sign : sign,
				coSign : coSign,
				counterSign : counterSign,
				signBatchJSON : signBatchJSON,
				signBatchXML : signBatchXML,
				selectCertificate : selectCertificate,
				saveDataToFile : saveDataToFile,
				signAndSaveToFile : signAndSaveToFile,
				getFileNameContentBase64: getFileNameContentBase64,
				getMultiFileNameContentBase64 : getMultiFileNameContentBase64,
				setServlets : setServlets,
				setStickySignatory : setStickySignatory,
				setLocale : setLocale,
				getErrorMessage : getErrorMessage,
				getErrorType : getErrorType,
				getErrorCode : getErrorCode,
				getErrorCodeNumber : getErrorCodeNumber
			}
		});
		
		/* Metodos que publicamos del objeto cliente. */
		return {

			VERSION : VERSION,

			/* Variables para la comprobacion de hora. */		
			CHECKTIME_NO : CHECKTIME_NO,
			CHECKTIME_RECOMMENDED : CHECKTIME_RECOMMENDED,
			CHECKTIME_OBLIGATORY : CHECKTIME_OBLIGATORY,

			/* Parametros y metodos deprecados */
			JAVA_ARGUMENTS : JAVA_ARGUMENTS,
			SYSTEM_PROPERTIES : SYSTEM_PROPERTIES,
			setForceAFirma : setForceAFirma,
			cargarMiniApplet : cargarAppAfirma,
			echo : echo,
			setJnlpService: setJnlpService,
			isJNLP : isJNLP,
			needNativeAppInstalled : needNativeAppInstalled,

			/* Constantes para configurar un almacen de certificados concreto. */		
			KEYSTORE_WINDOWS : KEYSTORE_WINDOWS,
			KEYSTORE_APPLE : KEYSTORE_APPLE,
			KEYSTORE_PKCS12 : KEYSTORE_PKCS12,
			KEYSTORE_PKCS11 : KEYSTORE_PKCS11,
			KEYSTORE_MOZILLA : KEYSTORE_MOZILLA,
			KEYSTORE_SHARED_NSS : KEYSTORE_SHARED_NSS,
			KEYSTORE_JAVA : KEYSTORE_JAVA,
			KEYSTORE_JCEKS : KEYSTORE_JCEKS,
			KEYSTORE_JAVACE : KEYSTORE_JAVACE,
			KEYSTORE_DNIE : KEYSTORE_DNIE,

			/* Constantes para la configuracion de reintentos de conexion */
			AUTOFIRMA_LAUNCHING_TIME : AUTOFIRMA_LAUNCHING_TIME,
			AUTOFIRMA_CONNECTION_RETRIES : AUTOFIRMA_CONNECTION_RETRIES,

			/* Metodos de conexion con la aplicacion nativa. */
			cargarAppAfirma : cargarAppAfirma,
			sign : sign,
			coSign : coSign,
			cosign : cosign,
			counterSign : counterSign,
			createBatch : createBatch,
			addDocumentToBatch : addDocumentToBatch,
			setLocalBatchProcess : setLocalBatchProcess,
			signBatchProcess : signBatchJSON,
			signBatch : signBatchXML,
			selectCertificate : selectCertificate,
			signAndSaveToFile : signAndSaveToFile,
			getCurrentLog : getCurrentLog,

			/* Gestion de ficheros. */
			saveDataToFile : saveDataToFile,
			getFileNameContentBase64: getFileNameContentBase64,
			getMultiFileNameContentBase64 : getMultiFileNameContentBase64,

			/* Configuracion */
			checkTime : checkTime,
			setKeyStore : setKeyStore,
			setForceWSMode : setForceWSMode,
			setServlets : setServlets,
			setPortRange : setPortRange,
			setStickySignatory : setStickySignatory,
			setLocale : setLocale,
			setMinimumClientVersion : setMinimumClientVersion,
			setAppName : setAppName,
			setServiceTimeout : setServiceTimeout,
			enableProgressDialog : enableProgressDialog,

			/* Gestion de errores */
			getErrorMessage : getErrorMessage,
			getErrorType : getErrorType,
			getErrorCode : getErrorCode,
			getErrorCodeNumber : getErrorCodeNumber,

			/* Utilidad JavaScript*/
			getBase64FromText : getBase64FromText,
			getTextFromBase64 : getTextFromBase64,
			downloadRemoteData : downloadRemoteData,

			/* Comprobacion de entorno */
			isAndroid : Platform.isAndroid,
			isIOS : Platform.isIOS
		};
})(window, undefined);


/**
 * Mantenemos una copia del objeto de despliegue usando el nombre de variable anterior
 * por compatibilidad con los despliegues actuales.
 */
var MiniApplet = AutoScript;

/** Base64 encode / decode
 *  http://www.webtoolkit.info/ */
var Base64 = {

		/* private property */
		_keyStr : "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/=",
		_keyStr_URL_SAFE : "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_=",

		/* public method for encoding */
		encode : function (input, URL_SAFE) {
			
			var keyStr = (URL_SAFE == true) ? this._keyStr_URL_SAFE : this._keyStr;
			
			var output = "";
			var chr1, chr2, chr3, enc1, enc2, enc3, enc4;
			var i = 0;

			input = Base64._utf8_encode(input);

			while (i < input.length) {

				chr1 = input.charCodeAt(i++);
				chr2 = input.charCodeAt(i++);
				chr3 = input.charCodeAt(i++);

				enc1 = chr1 >> 2;
				enc2 = ((chr1 & 3) << 4) | (chr2 >> 4);
				enc3 = ((chr2 & 15) << 2) | (chr3 >> 6);
				enc4 = chr3 & 63;

				if (isNaN(chr2)) {
					enc3 = enc4 = 64;
				} else if (isNaN(chr3)) {
					enc4 = 64;
				}

				output = output +
				keyStr.charAt(enc1) + keyStr.charAt(enc2) +
				keyStr.charAt(enc3) + keyStr.charAt(enc4);

			}

			return output;
		},

		/* Codifica los datos binarios obtenidos en un ArrayBuffer. */
		encodeArrayBuffer : function(input, URL_SAFE) {
			
			var uInt8Array = new Uint8Array(input);
		    var i = uInt8Array.length;
		    var binaryString = new Array(i);
		    while (i--)
		    {
		      binaryString[i] = String.fromCharCode(uInt8Array[i]);
		    }

		    return URL_SAFE ?
		    		window.btoa(binaryString.join('')).replace('+', '-').replace('/', '_') :
		    			window.btoa(binaryString.join(''));
		},
		
		/** Codifica un array de bytes a Base64.
		 *  @param {Array.<number>|Uint8Array} input An array of bytes (numbers with
		 *     value in [0, 255]) to encode.
		 * @param {boolean=} opt_webSafe Boolean indicating we should use the
		 *     alternative alphabet.
		 * @return {string} The base64 encoded string. */
		encodeByteArray : function(input, URL_SAFE) {

		  var keyStr = (URL_SAFE == true) ? this._keyStr_URL_SAFE : this._keyStr;

		  var output = [];

		  for (var i = 0; i < input.length; i += 3) {
		    var byte1 = input[i];
		    var haveByte2 = i + 1 < input.length;
		    var byte2 = haveByte2 ? input[i + 1] : 0;
		    var haveByte3 = i + 2 < input.length;
		    var byte3 = haveByte3 ? input[i + 2] : 0;

		    var outByte1 = byte1 >> 2;
		    var outByte2 = ((byte1 & 0x03) << 4) | (byte2 >> 4);
		    var outByte3 = ((byte2 & 0x0F) << 2) | (byte3 >> 6);
		    var outByte4 = byte3 & 0x3F;

		    if (!haveByte3) {
		      outByte4 = 64;

		      if (!haveByte2) {
		        outByte3 = 64;
		      }
		    }

		    output.push(keyStr.charAt(outByte1),
		    			keyStr.charAt(outByte2),
		    			keyStr.charAt(outByte3),
		    			keyStr.charAt(outByte4));
		  }

		  return output.join('');
		},
		
		/* public method for decoding */
		decode : function (input, URL_SAFE) {
			
			var keyStr = (URL_SAFE == true) ? this._keyStr_URL_SAFE : this._keyStr;
			
			var output = "";
			var chr1, chr2, chr3;
			var enc1, enc2, enc3, enc4;
			var i = 0;

			input = (URL_SAFE == true) ? input.replace(/[^A-Za-z0-9\-\_\=]/g, "") : input.replace(/[^A-Za-z0-9\+\/\=]/g, "");

			while (i < input.length) {

				enc1 = keyStr.indexOf(input.charAt(i++));
				enc2 = keyStr.indexOf(input.charAt(i++));
				enc3 = keyStr.indexOf(input.charAt(i++));
				enc4 = keyStr.indexOf(input.charAt(i++));

				chr1 = (enc1 << 2) | (enc2 >> 4);
				chr2 = ((enc2 & 15) << 4) | (enc3 >> 2);
				chr3 = ((enc3 & 3) << 6) | enc4;

				output = output + String.fromCharCode(chr1);

				if (enc3 != 64) {
					output = output + String.fromCharCode(chr2);
				}
				if (enc4 != 64) {
					output = output + String.fromCharCode(chr3);
				}

			}

			output = Base64._utf8_decode(output);

			return output;

		},

		/* private method for UTF-8 encoding */
		_utf8_encode : function (string) {
			string = string.replace(/\r\n/g,"\n");
			var utftext = "";

			for (var n = 0; n < string.length; n++) {

				var c = string.charCodeAt(n);

				if (c < 128) {
					utftext += String.fromCharCode(c);
				}
				else if((c > 127) && (c < 2048)) {
					utftext += String.fromCharCode((c >> 6) | 192);
					utftext += String.fromCharCode((c & 63) | 128);
				}
				else {
					utftext += String.fromCharCode((c >> 12) | 224);
					utftext += String.fromCharCode(((c >> 6) & 63) | 128);
					utftext += String.fromCharCode((c & 63) | 128);
				}

			}

			return utftext;
		},

		/* private method for UTF-8 decoding */
		_utf8_decode : function (utftext) {
			var string = "";
			var i = 0;
			var c = 0;
			var c1 = 0;
			var c2 = 0;

			while ( i < utftext.length ) {

				c = utftext.charCodeAt(i);

				if (c < 128) {
					string += String.fromCharCode(c);
					i++;
				}
				else if((c > 191) && (c < 224)) {
					c2 = utftext.charCodeAt(i+1);
					string += String.fromCharCode(((c & 31) << 6) | (c2 & 63));
					i += 2;
				}
				else {
					c2 = utftext.charCodeAt(i+1);
					var c3 = utftext.charCodeAt(i+2);
					string += String.fromCharCode(((c & 15) << 12) | ((c2 & 63) << 6) | (c3 & 63));
					i += 3;
				}
			}

			return string;
		}
};

/** Paul Tero, July 2001
 * http://www.tero.co.uk/des/
 * 
 * Optimised for performance with large blocks by Michael Hayworth, November 2001
 * http://www.netdealing.com
 * 
 * THIS SOFTWARE IS PROVIDED "AS IS" AND
 * ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED.  IN NO EVENT SHALL THE AUTHOR OR CONTRIBUTORS BE LIABLE
 * FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 * DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS
 * OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
 * HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
 * LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY
 * OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF
 * SUCH DAMAGE. */
var Cipher = {
	tableStr : "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/",
	tableStr_URL_SAFE : "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_",
	
	/* des
	 * this takes the key, the message, and whether to encrypt or decrypt */
	des : function  (key, message, encrypt, mode, iv, padding) {
		//declaring this locally speeds things up a bit
		var spfunction1 = new Array (0x1010400,0,0x10000,0x1010404,0x1010004,0x10404,0x4,0x10000,0x400,0x1010400,0x1010404,0x400,0x1000404,0x1010004,0x1000000,0x4,0x404,0x1000400,0x1000400,0x10400,0x10400,0x1010000,0x1010000,0x1000404,0x10004,0x1000004,0x1000004,0x10004,0,0x404,0x10404,0x1000000,0x10000,0x1010404,0x4,0x1010000,0x1010400,0x1000000,0x1000000,0x400,0x1010004,0x10000,0x10400,0x1000004,0x400,0x4,0x1000404,0x10404,0x1010404,0x10004,0x1010000,0x1000404,0x1000004,0x404,0x10404,0x1010400,0x404,0x1000400,0x1000400,0,0x10004,0x10400,0,0x1010004);
		var spfunction2 = new Array (-0x7fef7fe0,-0x7fff8000,0x8000,0x108020,0x100000,0x20,-0x7fefffe0,-0x7fff7fe0,-0x7fffffe0,-0x7fef7fe0,-0x7fef8000,-0x80000000,-0x7fff8000,0x100000,0x20,-0x7fefffe0,0x108000,0x100020,-0x7fff7fe0,0,-0x80000000,0x8000,0x108020,-0x7ff00000,0x100020,-0x7fffffe0,0,0x108000,0x8020,-0x7fef8000,-0x7ff00000,0x8020,0,0x108020,-0x7fefffe0,0x100000,-0x7fff7fe0,-0x7ff00000,-0x7fef8000,0x8000,-0x7ff00000,-0x7fff8000,0x20,-0x7fef7fe0,0x108020,0x20,0x8000,-0x80000000,0x8020,-0x7fef8000,0x100000,-0x7fffffe0,0x100020,-0x7fff7fe0,-0x7fffffe0,0x100020,0x108000,0,-0x7fff8000,0x8020,-0x80000000,-0x7fefffe0,-0x7fef7fe0,0x108000);
		var spfunction3 = new Array (0x208,0x8020200,0,0x8020008,0x8000200,0,0x20208,0x8000200,0x20008,0x8000008,0x8000008,0x20000,0x8020208,0x20008,0x8020000,0x208,0x8000000,0x8,0x8020200,0x200,0x20200,0x8020000,0x8020008,0x20208,0x8000208,0x20200,0x20000,0x8000208,0x8,0x8020208,0x200,0x8000000,0x8020200,0x8000000,0x20008,0x208,0x20000,0x8020200,0x8000200,0,0x200,0x20008,0x8020208,0x8000200,0x8000008,0x200,0,0x8020008,0x8000208,0x20000,0x8000000,0x8020208,0x8,0x20208,0x20200,0x8000008,0x8020000,0x8000208,0x208,0x8020000,0x20208,0x8,0x8020008,0x20200);
		var spfunction4 = new Array (0x802001,0x2081,0x2081,0x80,0x802080,0x800081,0x800001,0x2001,0,0x802000,0x802000,0x802081,0x81,0,0x800080,0x800001,0x1,0x2000,0x800000,0x802001,0x80,0x800000,0x2001,0x2080,0x800081,0x1,0x2080,0x800080,0x2000,0x802080,0x802081,0x81,0x800080,0x800001,0x802000,0x802081,0x81,0,0,0x802000,0x2080,0x800080,0x800081,0x1,0x802001,0x2081,0x2081,0x80,0x802081,0x81,0x1,0x2000,0x800001,0x2001,0x802080,0x800081,0x2001,0x2080,0x800000,0x802001,0x80,0x800000,0x2000,0x802080);
		var spfunction5 = new Array (0x100,0x2080100,0x2080000,0x42000100,0x80000,0x100,0x40000000,0x2080000,0x40080100,0x80000,0x2000100,0x40080100,0x42000100,0x42080000,0x80100,0x40000000,0x2000000,0x40080000,0x40080000,0,0x40000100,0x42080100,0x42080100,0x2000100,0x42080000,0x40000100,0,0x42000000,0x2080100,0x2000000,0x42000000,0x80100,0x80000,0x42000100,0x100,0x2000000,0x40000000,0x2080000,0x42000100,0x40080100,0x2000100,0x40000000,0x42080000,0x2080100,0x40080100,0x100,0x2000000,0x42080000,0x42080100,0x80100,0x42000000,0x42080100,0x2080000,0,0x40080000,0x42000000,0x80100,0x2000100,0x40000100,0x80000,0,0x40080000,0x2080100,0x40000100);
		var spfunction6 = new Array (0x20000010,0x20400000,0x4000,0x20404010,0x20400000,0x10,0x20404010,0x400000,0x20004000,0x404010,0x400000,0x20000010,0x400010,0x20004000,0x20000000,0x4010,0,0x400010,0x20004010,0x4000,0x404000,0x20004010,0x10,0x20400010,0x20400010,0,0x404010,0x20404000,0x4010,0x404000,0x20404000,0x20000000,0x20004000,0x10,0x20400010,0x404000,0x20404010,0x400000,0x4010,0x20000010,0x400000,0x20004000,0x20000000,0x4010,0x20000010,0x20404010,0x404000,0x20400000,0x404010,0x20404000,0,0x20400010,0x10,0x4000,0x20400000,0x404010,0x4000,0x400010,0x20004010,0,0x20404000,0x20000000,0x400010,0x20004010);
		var spfunction7 = new Array (0x200000,0x4200002,0x4000802,0,0x800,0x4000802,0x200802,0x4200800,0x4200802,0x200000,0,0x4000002,0x2,0x4000000,0x4200002,0x802,0x4000800,0x200802,0x200002,0x4000800,0x4000002,0x4200000,0x4200800,0x200002,0x4200000,0x800,0x802,0x4200802,0x200800,0x2,0x4000000,0x200800,0x4000000,0x200800,0x200000,0x4000802,0x4000802,0x4200002,0x4200002,0x2,0x200002,0x4000000,0x4000800,0x200000,0x4200800,0x802,0x200802,0x4200800,0x802,0x4000002,0x4200802,0x4200000,0x200800,0,0x2,0x4200802,0,0x200802,0x4200000,0x800,0x4000002,0x4000800,0x800,0x200002);
		var spfunction8 = new Array (0x10001040,0x1000,0x40000,0x10041040,0x10000000,0x10001040,0x40,0x10000000,0x40040,0x10040000,0x10041040,0x41000,0x10041000,0x41040,0x1000,0x40,0x10040000,0x10000040,0x10001000,0x1040,0x41000,0x40040,0x10040040,0x10041000,0x1040,0,0,0x10040040,0x10000040,0x10001000,0x41040,0x40000,0x41040,0x40000,0x10041000,0x1000,0x40,0x10040040,0x1000,0x41040,0x10001000,0x40,0x10000040,0x10040000,0x10040040,0x10000000,0x40000,0x10001040,0,0x10041040,0x40040,0x10000040,0x10040000,0x10001000,0x10001040,0,0x10041040,0x41000,0x41000,0x1040,0x1040,0x40040,0x10000000,0x10041000);

		//create the 16 or 48 subkeys we will need
		var keys = Cipher.des_createKeys (key);
		var m=0, i, j, temp, right1, right2, left, right, looping;
		var cbcleft, cbcleft2, cbcright, cbcright2;
		var endloop, loopinc;
		var len = message.length;
		var chunk = 0;
		//set up the loops for single and triple des
		var iterations = keys.length == 32 ? 3 : 9; //single or triple des
		if (iterations == 3) {looping = encrypt ? new Array (0, 32, 2) : new Array (30, -2, -2);}
		else {looping = encrypt ? new Array (0, 32, 2, 62, 30, -2, 64, 96, 2) : new Array (94, 62, -2, 32, 64, 2, 30, -2, -2);}

		//pad the message depending on the padding parameter
		if (padding == 2) message += "        "; //pad the message with spaces
		else if (padding == 1) {temp = 8-(len%8); message += String.fromCharCode (temp,temp,temp,temp,temp,temp,temp,temp); if (temp==8) len+=8;} //PKCS7 padding
		else if (!padding) message += "\0\0\0\0\0\0\0\0"; //pad the message out with null bytes

		//store the result here
		var result = "";
		var tempresult = "";

		if (mode == 1) { //CBC mode
			cbcleft = (iv.charCodeAt(m++) << 24) | (iv.charCodeAt(m++) << 16) | (iv.charCodeAt(m++) << 8) | iv.charCodeAt(m++);
			cbcright = (iv.charCodeAt(m++) << 24) | (iv.charCodeAt(m++) << 16) | (iv.charCodeAt(m++) << 8) | iv.charCodeAt(m++);
			m=0;
		}

		 //loop through each 64 bit chunk of the message
		while (m < len) {
			left = (message.charCodeAt(m++) << 24) | (message.charCodeAt(m++) << 16) | (message.charCodeAt(m++) << 8) | message.charCodeAt(m++);
			right = (message.charCodeAt(m++) << 24) | (message.charCodeAt(m++) << 16) | (message.charCodeAt(m++) << 8) | message.charCodeAt(m++);

			//for Cipher Block Chaining mode, xor the message with the previous result
			if (mode == 1) {if (encrypt) {left ^= cbcleft; right ^= cbcright;} else {cbcleft2 = cbcleft; cbcright2 = cbcright; cbcleft = left; cbcright = right;}}

			//first each 64 but chunk of the message must be permuted according to IP
			temp = ((left >>> 4) ^ right) & 0x0f0f0f0f; right ^= temp; left ^= (temp << 4);
			temp = ((left >>> 16) ^ right) & 0x0000ffff; right ^= temp; left ^= (temp << 16);
			temp = ((right >>> 2) ^ left) & 0x33333333; left ^= temp; right ^= (temp << 2);
			temp = ((right >>> 8) ^ left) & 0x00ff00ff; left ^= temp; right ^= (temp << 8);
			temp = ((left >>> 1) ^ right) & 0x55555555; right ^= temp; left ^= (temp << 1);

			left = ((left << 1) | (left >>> 31)); 
			right = ((right << 1) | (right >>> 31)); 

			//do this either 1 or 3 times for each chunk of the message
			for (j=0; j<iterations; j+=3) {
				endloop = looping[j+1];
				loopinc = looping[j+2];
				//now go through and perform the encryption or decryption  
				for (i=looping[j]; i!=endloop; i+=loopinc) { //for efficiency
					right1 = right ^ keys[i]; 
					right2 = ((right >>> 4) | (right << 28)) ^ keys[i+1];
					//the result is attained by passing these bytes through the S selection functions
					temp = left;
					left = right;
					right = temp ^ (spfunction2[(right1 >>> 24) & 0x3f] | spfunction4[(right1 >>> 16) & 0x3f]
						  | spfunction6[(right1 >>>  8) & 0x3f] | spfunction8[right1 & 0x3f]
						  | spfunction1[(right2 >>> 24) & 0x3f] | spfunction3[(right2 >>> 16) & 0x3f]
						  | spfunction5[(right2 >>>  8) & 0x3f] | spfunction7[right2 & 0x3f]);
				}
				temp = left; left = right; right = temp; //unreverse left and right
			} //for either 1 or 3 iterations

			//move then each one bit to the right
			left = ((left >>> 1) | (left << 31)); 
			right = ((right >>> 1) | (right << 31)); 

			//now perform IP-1, which is IP in the opposite direction
			temp = ((left >>> 1) ^ right) & 0x55555555; right ^= temp; left ^= (temp << 1);
			temp = ((right >>> 8) ^ left) & 0x00ff00ff; left ^= temp; right ^= (temp << 8);
			temp = ((right >>> 2) ^ left) & 0x33333333; left ^= temp; right ^= (temp << 2);
			temp = ((left >>> 16) ^ right) & 0x0000ffff; right ^= temp; left ^= (temp << 16);
			temp = ((left >>> 4) ^ right) & 0x0f0f0f0f; right ^= temp; left ^= (temp << 4);

			//for Cipher Block Chaining mode, xor the message with the previous result
			if (mode == 1) {if (encrypt) {cbcleft = left; cbcright = right;} else {left ^= cbcleft2; right ^= cbcright2;}}
			tempresult += String.fromCharCode ((left>>>24), ((left>>>16) & 0xff), ((left>>>8) & 0xff), (left & 0xff), (right>>>24), ((right>>>16) & 0xff), ((right>>>8) & 0xff), (right & 0xff));

			chunk += 8;
			if (chunk == 512) {result += tempresult; tempresult = ""; chunk = 0;}
		  } //for every 8 characters, or 64 bits in the message

		  //return the result as an array
		  return result + tempresult;
	},

	//this takes as input a 64 bit key (even though only 56 bits are used)
	//as an array of 2 integers, and returns 16 48 bit keys
	des_createKeys : function (key) {
		//declaring this locally speeds things up a bit
		var pc2bytes0  = new Array (0,0x4,0x20000000,0x20000004,0x10000,0x10004,0x20010000,0x20010004,0x200,0x204,0x20000200,0x20000204,0x10200,0x10204,0x20010200,0x20010204);
		var pc2bytes1  = new Array (0,0x1,0x100000,0x100001,0x4000000,0x4000001,0x4100000,0x4100001,0x100,0x101,0x100100,0x100101,0x4000100,0x4000101,0x4100100,0x4100101);
		var pc2bytes2  = new Array (0,0x8,0x800,0x808,0x1000000,0x1000008,0x1000800,0x1000808,0,0x8,0x800,0x808,0x1000000,0x1000008,0x1000800,0x1000808);
		var pc2bytes3  = new Array (0,0x200000,0x8000000,0x8200000,0x2000,0x202000,0x8002000,0x8202000,0x20000,0x220000,0x8020000,0x8220000,0x22000,0x222000,0x8022000,0x8222000);
		var pc2bytes4  = new Array (0,0x40000,0x10,0x40010,0,0x40000,0x10,0x40010,0x1000,0x41000,0x1010,0x41010,0x1000,0x41000,0x1010,0x41010);
		var pc2bytes5  = new Array (0,0x400,0x20,0x420,0,0x400,0x20,0x420,0x2000000,0x2000400,0x2000020,0x2000420,0x2000000,0x2000400,0x2000020,0x2000420);
		var pc2bytes6  = new Array (0,0x10000000,0x80000,0x10080000,0x2,0x10000002,0x80002,0x10080002,0,0x10000000,0x80000,0x10080000,0x2,0x10000002,0x80002,0x10080002);
		var pc2bytes7  = new Array (0,0x10000,0x800,0x10800,0x20000000,0x20010000,0x20000800,0x20010800,0x20000,0x30000,0x20800,0x30800,0x20020000,0x20030000,0x20020800,0x20030800);
		var pc2bytes8  = new Array (0,0x40000,0,0x40000,0x2,0x40002,0x2,0x40002,0x2000000,0x2040000,0x2000000,0x2040000,0x2000002,0x2040002,0x2000002,0x2040002);
		var pc2bytes9  = new Array (0,0x10000000,0x8,0x10000008,0,0x10000000,0x8,0x10000008,0x400,0x10000400,0x408,0x10000408,0x400,0x10000400,0x408,0x10000408);
		var pc2bytes10 = new Array (0,0x20,0,0x20,0x100000,0x100020,0x100000,0x100020,0x2000,0x2020,0x2000,0x2020,0x102000,0x102020,0x102000,0x102020);
		var pc2bytes11 = new Array (0,0x1000000,0x200,0x1000200,0x200000,0x1200000,0x200200,0x1200200,0x4000000,0x5000000,0x4000200,0x5000200,0x4200000,0x5200000,0x4200200,0x5200200);
		var pc2bytes12 = new Array (0,0x1000,0x8000000,0x8001000,0x80000,0x81000,0x8080000,0x8081000,0x10,0x1010,0x8000010,0x8001010,0x80010,0x81010,0x8080010,0x8081010);
		var pc2bytes13 = new Array (0,0x4,0x100,0x104,0,0x4,0x100,0x104,0x1,0x5,0x101,0x105,0x1,0x5,0x101,0x105);

		//how many iterations (1 for des, 3 for triple des)
		var iterations = key.length > 8 ? 3 : 1; //changed by Paul 16/6/2007 to use Triple DES for 9+ byte keys
		//stores the return keys
		var keys = new Array (32 * iterations);
		//now define the left shifts which need to be done
		var shifts = new Array (0, 0, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 0);
		//other variables
		var lefttemp, righttemp, m=0, n=0, temp;

		for (var j=0; j<iterations; j++) { //either 1 or 3 iterations
			var left = (key.charCodeAt(m++) << 24) | (key.charCodeAt(m++) << 16) | (key.charCodeAt(m++) << 8) | key.charCodeAt(m++);
			var right = (key.charCodeAt(m++) << 24) | (key.charCodeAt(m++) << 16) | (key.charCodeAt(m++) << 8) | key.charCodeAt(m++);

			temp = ((left >>> 4) ^ right) & 0x0f0f0f0f; right ^= temp; left ^= (temp << 4);
			temp = ((right >>> -16) ^ left) & 0x0000ffff; left ^= temp; right ^= (temp << -16);
			temp = ((left >>> 2) ^ right) & 0x33333333; right ^= temp; left ^= (temp << 2);
			temp = ((right >>> -16) ^ left) & 0x0000ffff; left ^= temp; right ^= (temp << -16);
			temp = ((left >>> 1) ^ right) & 0x55555555; right ^= temp; left ^= (temp << 1);
			temp = ((right >>> 8) ^ left) & 0x00ff00ff; left ^= temp; right ^= (temp << 8);
			temp = ((left >>> 1) ^ right) & 0x55555555; right ^= temp; left ^= (temp << 1);

			//the right side needs to be shifted and to get the last four bits of the left side
			temp = (left << 8) | ((right >>> 20) & 0x000000f0);
			//left needs to be put upside down
			left = (right << 24) | ((right << 8) & 0xff0000) | ((right >>> 8) & 0xff00) | ((right >>> 24) & 0xf0);
			right = temp;

			//now go through and perform these shifts on the left and right keys
			for (var i=0; i < shifts.length; i++) {
				//shift the keys either one or two bits to the left
				if (shifts[i]) {left = (left << 2) | (left >>> 26); right = (right << 2) | (right >>> 26);}
				else {left = (left << 1) | (left >>> 27); right = (right << 1) | (right >>> 27);}
				left &= -0xf; right &= -0xf;

				//now apply PC-2, in such a way that E is easier when encrypting or decrypting
				//this conversion will look like PC-2 except only the last 6 bits of each byte are used
				//rather than 48 consecutive bits and the order of lines will be according to 
				//how the S selection functions will be applied: S2, S4, S6, S8, S1, S3, S5, S7
				lefttemp = pc2bytes0[left >>> 28] | pc2bytes1[(left >>> 24) & 0xf]
					  | pc2bytes2[(left >>> 20) & 0xf] | pc2bytes3[(left >>> 16) & 0xf]
					  | pc2bytes4[(left >>> 12) & 0xf] | pc2bytes5[(left >>> 8) & 0xf]
					  | pc2bytes6[(left >>> 4) & 0xf];
				righttemp = pc2bytes7[right >>> 28] | pc2bytes8[(right >>> 24) & 0xf]
						| pc2bytes9[(right >>> 20) & 0xf] | pc2bytes10[(right >>> 16) & 0xf]
						| pc2bytes11[(right >>> 12) & 0xf] | pc2bytes12[(right >>> 8) & 0xf]
						| pc2bytes13[(right >>> 4) & 0xf];
				temp = ((righttemp >>> 16) ^ lefttemp) & 0x0000ffff; 
				keys[n++] = lefttemp ^ temp; keys[n++] = righttemp ^ (temp << 16);
			}
		} //for each iterations
		  //return the keys we've created
		return keys;
	},

	//Convierte una cadena a Base 64. Debido a un error en el algoritmo original, pasaremos
	// de cadena a hexadecimal y de hexadecimal a Base64
	stringToBase64 : function  (s) {

		// Para realizar la transformacion, primero debemos convertir a hexadecimal y luego a cadena
		
		// A hexadecimal
		var str = "";
		var hexes = new Array ("0","1","2","3","4","5","6","7","8","9","a","b","c","d","e","f");
		for (var i=0; i<s.length; i++) {str += hexes [s.charCodeAt(i) >> 4] + hexes [s.charCodeAt(i) & 0xf];}
		
		// A cadena
		var byteString;
		var byteArray = str.replace(/\r|\n/g, "").replace(/([\da-fA-F]{2}) ?/g, "0x$1 ").replace(/ +$/, "").split(" ");
		
		// Vaciamos la cadena por liberar recursos
		str = "";
		
		try {
			byteString = String.fromCharCode.apply(null, byteArray);
		} catch (e) {
			var byteString = "";
			for (var i = 0, len = byteArray.length; i < len; i++) {
				byteString += String.fromCharCode(byteArray[i]);
			}
		}

		return Cipher.btoa(byteString, null);
	},

	//Convert a base64 string into a normal string
	base64ToString : function(s) {
		//the base 64 characters
		var BASE64 = new Array ('A','B','C','D','E','F','G','H','I','J','K','L','M','N','O','P','Q','R','S','T','U','V','W','X','Y','Z','a','b','c','d','e','f','g','h','i','j','k','l','m','n','o','p','q','r','s','t','u','v','w','x','y','z','0','1','2','3','4','5','6','7','8','9','+','/');
			
		var decode = new Object();
		for (var i=0; i<BASE64.length; i++) {decode[BASE64[i]] = i;} //inverse of the array
		decode['='] = 0; //add the equals sign as well
		var r = "", c1, c2, c3, c4, len=s.length; //define variables
		s += "===="; //just to make sure it is padded correctly
		for (var i=0; i<len; i+=4) { //4 input characters at a time
			c1 = s.charAt(i); //the 1st base64 input characther
			c2 = s.charAt(i+1);
			c3 = s.charAt(i+2);
			c4 = s.charAt(i+3);
			r += String.fromCharCode (((decode[c1] << 2) & 0xff) | (decode[c2] >> 4)); //reform the string
			if (c3 != '=') r += String.fromCharCode (((decode[c2] << 4) & 0xff) | (decode[c3] >> 2));
			if (c4 != '=') r += String.fromCharCode (((decode[c3] << 6) & 0xff) | decode[c4]);
		}
		return r;
	},

	// --- Funciones para pasar de Hexadecimal a base64

	btoa : function  (bin, urlSafe) {
		var table = (urlSafe == true ? Cipher.tableStr_URL_SAFE : Cipher.tableStr).split("");
			
		for (var i = 0, j = 0, len = bin.length / 3, base64 = []; i < len; ++i) {
			var a = bin.charCodeAt(j++), b = bin.charCodeAt(j++), c = bin.charCodeAt(j++);
			if ((a | b | c) > 255) throw new Error("String contains an invalid character");
			base64[base64.length] = table[a >> 2] + table[((a << 4) & 63) | (b >> 4)] +
			(isNaN(b) ? "=" : table[((b << 2) & 63) | (c >> 6)]) +
			(isNaN(b + c) ? "=" : table[c & 63]);
		}
		return base64.join("");
	}
};