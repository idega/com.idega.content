package com.idega.content.util;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.logging.Level;
import java.util.logging.Logger;
import java.util.regex.Pattern;

import com.idega.core.file.util.MimeType;
import com.idega.core.file.util.MimeTypeUtil;
import com.idega.core.file.util.UploadFileTypes;
import com.idega.idegaweb.IWMainApplication;
import com.idega.idegaweb.IWMainApplicationSettings;
import com.idega.util.CoreConstants;
import com.idega.util.ListUtil;
import com.idega.util.StringUtil;

public class UploadUtil {

	private static final Logger LOGGER = Logger.getLogger(UploadUtil.class.getName());

	private static final UploadUtil instance = new UploadUtil();

	private UploadUtil() {}

	public static final UploadUtil getInstance() {
		return instance;
	}

	public List<String> getAllowedMediaTypes(IWMainApplicationSettings settings) {
		settings = settings == null ?
				IWMainApplication.getDefaultIWMainApplication().getSettings() :
				settings;
		return StringUtil.getValuesFromString(
				settings.getProperty(
						"content.allowed_media_types",
						ListUtil.convertListToCommaseparatedString(
								Arrays.asList(
										MimeType.png.getMimeType(),
										MimeType.jpeg.getMimeType(),
										MimeTypeUtil.MIME_TYPE_PDF_1,
										MimeTypeUtil.MIME_TYPE_PDF_2,
										UploadFileTypes.DOCX,					// .docx
										UploadFileTypes.XLSX,					// .xlsx
										MimeType.doc.getMimeType(),				// .doc
										MimeType.xls.getMimeType(),				// .xls
										MimeTypeUtil.MIME_TYPE_OFFICE_OPEN_XML	// .xlsx
								)
						)
				),
				CoreConstants.COMMA
		);
	}

	private List<Pattern> getDangerousPatterns() {
		try {
			IWMainApplicationSettings settings = IWMainApplication.getDefaultIWMainApplication().getSettings();
			List<String> patterns = StringUtil.getValuesFromString(
					settings.getProperty(
							"content.dangerous_patterns",
							ListUtil.convertListToCommaseparatedString(
									Arrays.asList(
											"<script.*?>",
											"</script>",
											"<iframe.*?>",
											"<img\\s+[^>]*src=['\"]?https?://",
											"<img\\s+[^>]*src=['\"]?http?://",
											"document\\.cookie",
											"fetch\\(",
											"XMLHttpRequest",
											"<marquee",
											"localStorage\\.getItem",
											"sessionStorage\\.getItem",
											"<script",
											"new\\s+Image\\(\\)",
											"(?i)<script.*?>",
											"(?i)</script>",
											"(?i)document\\.cookie",
											"(?i)fetch\\(",
											"(?i)XMLHttpRequest",
											"(?i)onerror\\s*=",
											"(?i)javascript:",
											"(?i)file:\\/\\/",
											"(?i)macro"
									)
							)
					),
					CoreConstants.COMMA
			);
			if (ListUtil.isEmpty(patterns)) {
				return null;
			}

			List<Pattern> dangerousPatterns = new ArrayList<>();
			for (String pattern: patterns) {
				if (StringUtil.isEmpty(pattern)) {
					continue;
				}

				dangerousPatterns.add(Pattern.compile(pattern, Pattern.CASE_INSENSITIVE));
			}
			return dangerousPatterns;
		} catch (Exception e) {
			LOGGER.log(Level.WARNING, "Error getting dangerous patterns", e);
		}
		return null;
	}

	/**
	 * Scan the raw UTF-8 view, as in the previous core-only fallback.
	 * This does not unpack documents, inspect macros or replace malware scanning.
	 */
	public boolean isContentSuspicious(byte[] content) {
		if (content == null) {
			return false;
		}

		try {
			String text = new String(content, StandardCharsets.UTF_8);
			if (StringUtil.isEmpty(text)) {
				return true;
			}
			List<Pattern> patterns = getDangerousPatterns();
			if (ListUtil.isEmpty(patterns)) {
				return false;
			}
			for (Pattern pattern : patterns) {
				if (pattern.matcher(text).find()) {
					LOGGER.warning("Suspicious content detected in upload");
					return true;
				}
			}
			return false;
		} catch (Exception e) {
			LOGGER.log(Level.WARNING, "Error while checking if content is suspicious", e);
		}
		return false;
	}

	public String getSanitized(String content) {
		if (StringUtil.isEmpty(content)) {
			return content;
		}

		String sanitationPattern = IWMainApplication.getDefaultIWMainApplication().getSettings().getProperty("content.sanitation_pattern", "[^a-zA-Z0-9._/\\\\-]");
		if (StringUtil.isEmpty(sanitationPattern)) {
			return content;
		}

		return content.replaceAll(sanitationPattern, CoreConstants.UNDER);
	}

	public String getMimeType(byte[] bytes) {
		return UploadFileTypes.detect(bytes);
	}

}