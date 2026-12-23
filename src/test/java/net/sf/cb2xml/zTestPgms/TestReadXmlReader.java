package net.sf.cb2xml.zTestPgms;

import java.io.FileReader;
import java.io.IOException;

import javax.xml.stream.XMLInputFactory;
import javax.xml.stream.XMLStreamConstants;
import javax.xml.stream.XMLStreamException;
import javax.xml.stream.XMLStreamReader;

public class TestReadXmlReader {
	public static XMLStreamReader fileToDom(String fileName) {
		try {
			XMLInputFactory f = XMLInputFactory.newInstance();
			//		      factory.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_DTD, "");
			//		      factory.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_SCHEMA, "");
			//		      factory.setFeature(javax.xml.XMLConstants.FEATURE_SECURE_PROCESSING, true);
//			factory.setProperty(javax.xml.XMLConstants.ACCESS_EXTERNAL_DTD, "");
//			factory.setProperty(javax.xml.stream.isSupportingExternalEntities,false);
			f.setProperty(XMLInputFactory.SUPPORT_DTD, false);
			f.setProperty(XMLInputFactory.IS_SUPPORTING_EXTERNAL_ENTITIES, false);
			f.setXMLResolver((publicId, systemId, baseURI, namespace) -> {
			    throw new XMLStreamException("External references are not allowed");
			});
			
			XMLStreamReader xmlStreamReader = f.createXMLStreamReader(new FileReader(fileName));
			int type = xmlStreamReader.getEventType();
			while (type != XMLStreamConstants.END_DOCUMENT) {
				//type = xmlStreamReader.getEventType();
				switch (type) {
				case (XMLStreamConstants.START_ELEMENT) :
		            String name = xmlStreamReader.getName().toString().toLowerCase();
				
				System.out.println(name);
				}
				type = xmlStreamReader.next();
			}
			return xmlStreamReader;
		}
		catch (Exception e) {
			e.printStackTrace();
			return null;
		}
	}

	public static void main(String[] args) throws IOException {
		String thisClass = "TestReadXmlDoc.class";
		String fileName = TestReadXmlReader.class.getResource(thisClass).getFile();
		String dir = fileName.substring(0, fileName.length() - thisClass.length());
		//dir = ;
		fileToDom(dir + "note.xml");
		
		System.out.println("done 1");
		
	}
}
