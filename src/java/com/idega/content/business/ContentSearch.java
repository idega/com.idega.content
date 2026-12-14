/*
 * $Id: ContentSearch.java,v 1.42 2009/05/15 07:23:54 valdas Exp $ Created on Jan
 * 17, 2005
 *
 * Copyright (C) 2005 Idega Software hf. All Rights Reserved.
 *
 * This software is the proprietary information of Idega hf. Use is subject to
 * license terms.
 */
package com.idega.content.business;

import java.text.ParseException;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TimeZone;

import javax.faces.component.UIComponent;
import javax.jcr.RepositoryException;

import com.idega.content.presentation.WebDAVDocumentDeleter;
import com.idega.core.builder.data.ICPage;
import com.idega.core.search.business.Search;
import com.idega.core.search.business.SearchPlugin;
import com.idega.core.search.business.SearchQuery;
import com.idega.core.search.business.SearchResult;
import com.idega.core.search.data.AdvancedSearchQuery;
import com.idega.core.search.data.BasicSearch;
import com.idega.core.search.data.SimpleSearchQuery;
import com.idega.core.search.presentation.SearchResults;
import com.idega.idegaweb.IWBundle;
import com.idega.idegaweb.IWMainApplication;
import com.idega.idegaweb.IWResourceBundle;
import com.idega.idegaweb.UnavailableIWContext;
import com.idega.presentation.IWContext;
import com.idega.presentation.Layer;
import com.idega.presentation.Span;
import com.idega.presentation.text.Link;
import com.idega.presentation.text.Text;
import com.idega.repository.RepositoryService;
import com.idega.repository.bean.RepositoryItem;
import com.idega.util.CoreConstants;
import com.idega.util.ListUtil;
import com.idega.util.expression.ELUtil;

/**
 *
 * Last modified: $Date: 2009/05/15 07:23:54 $ by $Author: valdas $ This class
 * implements the Searchplugin interface and can therefore be used in a Search
 * block (com.idega.core.search)<br>
 * for searching contents and properties (metadata) of the files in the iwfile
 * system. To use it simply register this class as a iw.searchable component in
 * a bundle.
 *
 * TODO Load the dasl searches from files! (only once?)
 *
 * @author <a href="mailto:eiki@idega.com">Eirikur S. Hrafnsson</a>
 * @version $Revision: 1.42 $
 */
public class ContentSearch extends Object implements SearchPlugin{

	//private static final String DASL_WHERE_XML_SNIPPET = "</D:where>";
	public static final String SEARCH_NAME_LOCALIZABLE_KEY = "content_search.name";
	public static final String SEARCH_UPLOAD_DATE_LOCALIZABLE_KEY = "content_search.upload_date";
	public static final String SEARCH_DESCRIPTION_LOCALIZABLE_KEY = "content_search.description";
	public static final String SEARCH_TYPE = "document";
	public static final String DOCUMENT_SEARCH_WORD_PARAMETER_NAME = "doc_s_word";
	public static final String DOCUMENT_TYPE_PARAMETER_NAME = "doc_type";
	public static final String DOCUMENT_ORDERING_PARAMETER_NAME = "doc_order";
	public static final String DOCUMENT_ORDERING_BY_DATE = "doc_order_date";
	public static final String DOCUMENT_ORDERING_BY_NAME = "doc_order_name";
	public static final String DOCUMENT_ORDERING_BY_SIZE = "doc_order_size";
	private String httpURL;

	protected String scopeURI = "files";
	protected String propertyToOrderBy = "displayname";
	protected boolean useDescendingOrder = false;
	protected boolean ignoreFolders = true;
	protected int numberOfResultItems = -1;
	protected boolean useRootAccessForSearch = false;
	protected boolean hideParentFolderPath = false;
	protected boolean hideFileExtension = false;
	protected boolean showDateColumn = false;

	protected static final String ORDER_ASCENDING = "ascending";
	protected static final String ORDER_DESCENDING = "descending";
	private boolean showDeleteLink = false;
	private ICPage deletePage = null;

	/* STUFF FROM WebdavResource to handle better dates from repository */
	 /**
    * Date formats using for Date parsing.
    */
   public static final SimpleDateFormat formats[] = {
       new SimpleDateFormat("EEE, dd MMM yyyy HH:mm:ss zzz", Locale.US),
           new SimpleDateFormat("EEE MMM dd HH:mm:ss zzz yyyy", Locale.US),
           new SimpleDateFormat("EEEEEE, dd-MMM-yy HH:mm:ss zzz", Locale.US),
           new SimpleDateFormat("EEE MMMM d HH:mm:ss yyyy", Locale.US),
           new SimpleDateFormat("yyyy-MM-dd'T'HH:mm:ss'Z'", Locale.US),
           new SimpleDateFormat("yyyy-MM-dd'T'HH:mm:ss.sss'Z'", Locale.US)
   };


   /**
    * GMT timezone.
    */
   protected final static TimeZone gmtZone = TimeZone.getTimeZone("GMT");


   static {
       for (int i = 0; i < formats.length; i++) {
           formats[i].setTimeZone(gmtZone);
       }
   }

	/* STUFF ENDS FROM WebdavResource to handle better dates from repository */

	/**
	 * @return the scopeURI
	 */
	public String getScopeURI() {
		return this.scopeURI;
	}


	/**
	 * @param scopeURI the scopeURI to set
	 */
	public void setScopeURI(String scopeURI) {
		this.scopeURI = scopeURI;
	}

	public ContentSearch() {
		super();
	}

	public ContentSearch(IWMainApplication iwma) {
		this();
		initialize(iwma);
	}

	/*
	 * (non-Javadoc)
	 *
	 * @see com.idega.core.search.business.SearchPlugin#getAdvancedSearchSupportedParameters()
	 */
	@Override
	public List<String> getAdvancedSearchSupportedParameters() {
		return Arrays.asList(
				DOCUMENT_SEARCH_WORD_PARAMETER_NAME,
				DOCUMENT_TYPE_PARAMETER_NAME,
				DOCUMENT_ORDERING_PARAMETER_NAME
		);
	}

	/*
	 * (non-Javadoc)
	 *
	 * @see com.idega.core.search.business.SearchPlugin#getSupportsSimpleSearch()
	 */
	@Override
	public boolean getSupportsSimpleSearch() {
		return true;
	}

	/*
	 * (non-Javadoc)
	 *
	 * @see com.idega.core.search.business.SearchPlugin#getSupportsAdvancedSearch()
	 */
	@Override
	public boolean getSupportsAdvancedSearch() {
		return true;
	}

	/*
	 * (non-Javadoc)
	 *
	 * @see com.idega.core.search.business.SearchPlugin#initialize(com.idega.idegaweb.IWMainApplication)
	 */
	@Override
	public boolean initialize(IWMainApplication iwma) {
		this.httpURL = getRepositoryService().getWebdavServerURL();
		return httpURL != null;
	}

	/*
	 * (non-Javadoc)
	 *
	 * @see com.idega.core.search.business.SearchPlugin#destroy(com.idega.idegaweb.IWMainApplication)
	 */
	@Override
	public void destroy(IWMainApplication iwma) {
	}

	//	TODO: implement
	public Search createSearch(SearchQuery searchQuery, List<String> searchRequests) {
		List<SearchResult> results = new ArrayList<>();
		BasicSearch searcher = new BasicSearch();
		searcher.setSearchName(getSearchName());
		searcher.setSearchType(SEARCH_TYPE);
		searcher.setSearchQuery(searchQuery);

		Collection<String> nodes = new ArrayList<>();
		try {
			String[] scopeURIs = getScopeURI().split(CoreConstants.COMMA);
			for(String scopeURI : scopeURIs) {
				nodes.addAll(getRepositoryService().getChildNodesAsRootUserRecursively(scopeURI));
			}
		} catch (RepositoryException e) {
			e.printStackTrace();
		}

		Map<String, Boolean> addedNodes = new HashMap<>();
		if (!ListUtil.isEmpty(nodes)) {
			for (final String node: nodes) {
				if (addedNodes.containsKey(node)) {
					continue;
				}

				for (String request: searchRequests) {
					if ("*.*".equals(request) || "*".equals(request) || request.indexOf("<D:contains>*.*</D:contains>") != -1) {
						try {
							final RepositoryItem item = getRepositoryService().getRepositoryItemAsRootUser(node);
							if (item.isCollection()) {
								continue;
							}

							results.add(new SearchResult() {
								@Override
								public String getSearchResultURI() {
									return CoreConstants.WEBDAV_SERVLET_URI + item.getAbsolutePath();
								}

								@Override
								public String getSearchResultType() {
									// TODO Auto-generated method stub
									return null;
								}

								@Override
								public String getSearchResultName() {
									return item.getName();
								}

								@Override
								public String getSearchResultExtraInformation() {
									// TODO Auto-generated method stub
									return null;
								}

								@Override
								public Map<String, Object> getSearchResultAttributes() {
									// TODO Auto-generated method stub
									return null;
								}

								@Override
								public String getSearchResultAbstract() {
									// TODO Auto-generated method stub
									return null;
								}
							});
							addedNodes.put(node, Boolean.TRUE);
						} catch (Exception e) {
							e.printStackTrace();
						}
					}
				}
			}
		}

		searcher.setSearchResults(results);
		return searcher;
	}

	@Override
	public Search createSearch(SearchQuery searchQuery) {
		List<String> l = new ArrayList<>();
		try {
			if (searchQuery instanceof AdvancedSearchQuery) {
				String content = getAdvancedContentSearch(searchQuery);
				l.add(content);
			}
			else if (searchQuery instanceof SimpleSearchQuery) {
				//Searches both at the same time
				String combinedSearch = getCombinedContentAndPropertySearch(searchQuery);

				l.add(combinedSearch);
			}
		}
		catch (RepositoryException e) {
			e.printStackTrace();
		}
		return createSearch(searchQuery, l);
	}

	//	TODO: implement
	protected String getAdvancedContentSearch(SearchQuery searchQuery) throws RepositoryException {
		return null;
	}

/**
 * Returns the searchword as "*searchword*"
 * @param modSearchWord
 * @return
 */
	protected String getWildCardSearchWord(String modSearchWord) {
		if(!"*".equals(modSearchWord)){
			if(!modSearchWord.startsWith("*")){
				modSearchWord = "*" + modSearchWord;
			}
			if(!modSearchWord.endsWith("*")){
				modSearchWord = modSearchWord+"*";
			}
		}
		return modSearchWord;
	}

	protected String getContentSearch(SearchQuery searchQuery) throws RepositoryException {
		return null;
	}

	protected String getPropertySearch(SearchQuery searchQuery) throws RepositoryException {
		return null;
	}

	protected String getCombinedContentAndPropertySearch(SearchQuery searchQuery) throws RepositoryException {
		String queryString = ((SimpleSearchQuery) searchQuery).getSimpleSearchQuery();
		StringBuffer searchXML = new StringBuffer();
		searchXML.append("<D:searchrequest xmlns:D='DAV:' xmlns:S='http://jakarta.apache.org/slide/'><D:basicsearch><D:select><D:prop><D:getcontentlength/><D:creationdate/><D:displayname/><D:getlastmodified/></D:prop></D:select>")
		.append("<D:from>")
		.append("<D:scope><D:href>").append(getScopeURI()).append("</D:href><D:depth>infinity</D:depth></D:scope>")
		.append("</D:from>")
		.append("<D:where>");
		if(isSetToIgnoreFolders()){
			searchXML.append("<D:and>");
		}
		searchXML.append("<D:or>");

		String[] tokens = queryString.split(" ");
		for (int i = 0; i < tokens.length; i++) {
			String searchWord = getWildCardSearchWord(tokens[i]);

			searchXML.append("<D:contains>").append(searchWord).append("</D:contains>")
			.append("<S:property-contains><D:prop><D:displayname/></D:prop><D:literal>").append(searchWord).append("</D:literal></S:property-contains>")
			.append("<S:property-contains><D:prop><D:creator-displayname/></D:prop><D:literal>").append(searchWord).append("</D:literal></S:property-contains>")
			.append("<S:property-contains><D:prop><D:comment/></D:prop><D:literal>").append(searchWord).append("</D:literal></S:property-contains>");
		}

		searchXML.append("</D:or>");
		if(isSetToIgnoreFolders()){
			searchXML.append("<D:not-is-collection/>")
			.append("</D:and>");
		}

		searchXML.append("</D:where>")
		.append("</D:basicsearch>")
		.append("</D:searchrequest>");

		String daslXML = addOrderingAndLimitingToDASLSearchXML(searchXML.toString());

		return daslXML;
	}

	/**
	 * Only searches the display name for files
	 * @param searchQuery
	 * @return
	 */
	protected String getDisplayNameSearch(SearchQuery searchQuery) {
		String queryString = ((SimpleSearchQuery) searchQuery).getSimpleSearchQuery();
		StringBuffer searchXML = new StringBuffer();
		searchXML.append("<D:searchrequest xmlns:D='DAV:' xmlns:S='http://jakarta.apache.org/slide/'><D:basicsearch><D:select><D:prop><D:getcontentlength/><D:creationdate/><D:displayname/><D:getlastmodified/></D:prop></D:select>")
		.append("<D:from>")
		.append("<D:scope><D:href>").append(getScopeURI()).append("</D:href><D:depth>infinity</D:depth></D:scope>")
		.append("</D:from>")
		.append("<D:where>");
		if(isSetToIgnoreFolders()){
			searchXML.append("<D:and>");
		}
		String[] tokens = queryString.split(" ");
		for (int i = 0; i < tokens.length; i++) {
			String searchWord = tokens[i];
			String wildCardSearchWord = getWildCardSearchWord(searchWord);
			searchXML.append("<S:property-contains><D:prop><D:displayname/></D:prop><D:literal>").append(wildCardSearchWord).append("</D:literal></S:property-contains>");
		}

		if(isSetToIgnoreFolders()){
			searchXML.append("<D:not-is-collection/>")
			.append("</D:and>");
		}

		searchXML.append("</D:where>")
		.append("</D:basicsearch>")
		.append("</D:searchrequest>");

		return searchXML.toString();
	}

	/**
	 * @param searchXML
	 * @return
	 */
	protected String addOrderingAndLimitingToDASLSearchXML(String searchXML) {
		return searchXML;
	}

	public boolean isSetToUseDescendingOrder() {
		return this.useDescendingOrder;
	}

	/**
	 * Set to true to reverse the order of the resultset
	 * @param useDescendingOrder
	 * @return
	 */
	public void setToUseDescendingOrder(boolean useDescendingOrder) {
		this.useDescendingOrder  = useDescendingOrder;
	}

	public boolean isSetToIgnoreFolders() {
		return this.ignoreFolders;
	}

	/**
	 * Set to true to ignore folders completely in searches
	 * @param ignoreFolders
	 * @return
	 */
	public void setToIgnoreFolders(boolean ignoreFolders) {
		this.ignoreFolders   = ignoreFolders;
	}

	public void setToShowDeleteLink(boolean show) {
		this.showDeleteLink = show;
	}

	public boolean isSetToShowDeleteLink() {
		return showDeleteLink;
	}

	public ICPage getDeletePage() {
		return deletePage;
	}

	public void setDeletePage(ICPage deletePage) {
		this.deletePage = deletePage;
	}

	@Override
	public Collection<UIComponent> getFileCreationDates(SearchResult result, IWResourceBundle iwrb) {
		Collection<UIComponent> coll = new ArrayList<>();
		if(isSetToShowDateColumn()) {
			Layer dateLayer = new Layer();
			dateLayer.setStyleClass(SearchResults.DEFAULT_LINK_STYLE_CLASS+"_file_date");

			String uri = result.getSearchResultURI();

			long creationDate = -1;
			try {
				creationDate = getRepositoryService().getCreationDate(uri);
			} catch (RepositoryException e) {
			}

			Date date = null;
			if(creationDate != -1) {
				date = new Date(creationDate);
			}

			String dateToShow = "";
			if(date != null) {
				dateToShow = new SimpleDateFormat("dd-MM-yyyy").format(date);
			}

			Text dateText = new Text(dateToShow);

			dateLayer.add(dateText);
			coll.add(dateLayer);
		}

		return coll;
	}

	@Override
	public Collection<UIComponent> getExtraRowElements(SearchResult result, IWResourceBundle iwrb) {
		Collection<UIComponent> coll = new ArrayList<>();
		if (isSetToShowDeleteLink()) {
			Layer deleteL = new Layer();
			deleteL.setStyleClass(SearchResults.DEFAULT_LINK_STYLE_CLASS+"_delete");
			Link dLink = new Link(new Span(new Text(iwrb.getLocalizedString("search_results.delete", "Delete"))));
			dLink.setToolTip(iwrb.getLocalizedString("search_results.delete", "Delete"));
			dLink.setMarkupAttribute("rel", iwrb.getLocalizedString("are_you_sure_you_want_to_delete_file", "Are you sure you want to delete file?"));
			if (deletePage != null) {
				dLink.setPage(deletePage);
			}
			String uri =  result.getSearchResultURI();
			if (uri != null) {
				dLink.addParameter(WebDAVDocumentDeleter.PARAMETER_PATH, uri);
			}
			deleteL.add(dLink);
			coll.add(deleteL);
		}

		return coll;
	}

	/*
	* (non-Javadoc)
	*
	* @see com.idega.core.search.business.SearchPlugin#getSearchName()
	*/
	@Override
	public String getSearchName() {
		IWBundle bundle = ContentUtil.getBundle();

		try {
		IWContext iwc = IWContext.getInstance();
		return bundle.getResourceBundle(iwc).getLocalizedString(SEARCH_NAME_LOCALIZABLE_KEY,"Documents");
		} catch (UnavailableIWContext e) {
		}

		return "Documents";
	}

	/*
	* (non-Javadoc)
	*
	* @see com.idega.core.search.business.SearchPlugin#getSearchDescription()
	*/
	@Override
	public String getSearchDescription() {
		IWBundle bundle = ContentUtil.getBundle();

		try {
			IWContext iwc = IWContext.getInstance();
			return bundle.getResourceBundle(iwc).getLocalizedString(SEARCH_DESCRIPTION_LOCALIZABLE_KEY,"Searches the contents of documents in an IdegaWeb file system.");
		} catch (UnavailableIWContext e) {}

		return "Searches the contents of documents in an IdegaWeb file system.";
	}

	@Override
	public String getSearchDateColumnName() {
		IWBundle bundle = ContentUtil.getBundle();

		try {
			IWContext iwc = IWContext.getInstance();
			return bundle.getResourceBundle(iwc).getLocalizedString(
					SEARCH_UPLOAD_DATE_LOCALIZABLE_KEY, "Upload Date");
		} catch (UnavailableIWContext e) {
		}

		return "Upload Date";
	}

	/**
	 * @return the propertyToOrderBy
	 */
	public String getPropertyToOrderBy() {
		return this.propertyToOrderBy;
	}

	/**
	 * @param propertyToOrderBy the propertyToOrderBy to set
	 */
	public void setPropertyToOrderBy(String propertyToOrderBy) {
		this.propertyToOrderBy = propertyToOrderBy;
	}

	/**
	 * @return the numberOfResultItems
	 */
	public int getNumberOfResultItemsToReturn() {
		return this.numberOfResultItems;
	}

	/**
	 * Sets the number of or limit of result items to return
	 * @param numberOfResultItems the numberOfResultItems to set
	 */
	public void setNumberOfResultItemsToReturn(int numberOfResultItems) {
		this.numberOfResultItems = numberOfResultItems;
	}

	@Override
	public Object clone(){
		ContentSearch obj = null;
		try {
			obj = (ContentSearch) super.clone();
		}
		catch (CloneNotSupportedException e) {
			e.printStackTrace();
		}
		return obj;
	}

	/**
	 * @return the useRootAccessForSearch
	 */
	public boolean isUsingRootAccessForSearch() {
		return this.useRootAccessForSearch;
	}

	/**
	 * Set to true if the content search should use the ROOT access for searching.<br>
	 * Does not give the user rights to open files beyond his access though.
	 * @param useRootAccessForSearch
	 */
	public void setToUseRootAccessForSearch(boolean useRootAccessForSearch) {
		this.useRootAccessForSearch = useRootAccessForSearch;
	}

	/**
	 * @return the hideFolderPath
	 */
	public boolean isSetToHideParentFolderPath() {
		return this.hideParentFolderPath;
	}

	/**
	 * If set to true the result will only state the parent folder of the result itm and not the full path
	 * @param hideParentFolderPath
	 */
	public void setToHideParentFolderPath(boolean hideParentFolderPath) {
		this.hideParentFolderPath = hideParentFolderPath;
	}

	/**
	 * @return if we are hiding the file extension or not
	 */
	public boolean isSetToHideFileExtensions() {
		return this.hideFileExtension;
	}

	/**
	 * If true the everything after the last "." of a file name is cut away
	 * @param hideFileExtension the hideFileExtension to set
	 */
	public void setToHideFileExtensions(boolean hideFileExtensions) {
		this.hideFileExtension = hideFileExtensions;
	}

    /**
     * Parse the <code>java.util.Date</code> string for HTTP-date.
     *
     * @return The parsed date.
     */
    protected Date parseDate(String dateValue) {

        Date date = null;
        if(dateValue!=null){
	        for (int i = 0; (date == null) && (i < formats.length); i++) {
	            try {
                    date = formats[i].parse(dateValue);
	            } catch (ParseException e) {
	            }
	        }
        }
        return date;
    }

	/**
	 * Does a simple DASL search (only displayname) and returns a collection of SearchResult objects. ContentSearch must have been initialized!
	 * @param searchString The display name you want to search for
	 * @param scope from what point in repository you want to start e.g. /files/public
	 * @return returns a collection of SearchResult objects
	 */
	public Collection<SearchResult> doSimpleDASLSearch(String searchString, String scope){
		Map<String, String> queryMap = new HashMap<>();
		queryMap.put("mysearchstring", searchString);

		this.setScopeURI(scope);
		return null;
	}

	@Override
	public String getSearchIdentifier() {
		return ContentUtil.getBundle().getComponentName(this.getClass());
	}

	@Override
	public String getResultImgByResultURI(String result_uri) {
		return null;
	}

	RepositoryService getRepositoryService() {
		return ELUtil.getInstance().getBean(RepositoryService.class);
	}

	public boolean isSetToShowDateColumn() {
		return showDateColumn;
	}

	public void setToShowDateColumn(boolean showDateColumn) {
		this.showDateColumn = showDateColumn;
	}

}