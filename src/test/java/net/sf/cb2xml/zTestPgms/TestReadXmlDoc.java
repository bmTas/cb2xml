package net.sf.cb2xml.zTestPgms;

import java.io.File;
import java.io.IOException;

import javax.xml.parsers.DocumentBuilderFactory;

import org.w3c.dom.Document;

import net.sf.cb2xml.util.XmlUtils;

public class TestReadXmlDoc {
	public static Document fileToDom(String fileName) {
		try {
			DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
			//		      factory.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_DTD, "");
			//		      factory.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_SCHEMA, "");
			//		      factory.setFeature(javax.xml.XMLConstants.FEATURE_SECURE_PROCESSING, true);
			//factory.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_STYLESHEET, false);
			return factory.newDocumentBuilder().parse(new File(fileName));
		}
		catch (Exception e) {
			e.printStackTrace();
			return null;
		}
	}

	public static void main(String[] args) throws IOException {
		String thisClass = "TestReadXmlDoc.class";
		String fileName = TestReadXmlDoc.class.getResource(thisClass).getFile();
		String dir = fileName.substring(0, fileName.length() - thisClass.length());
		
		XmlUtils.fileToDom(dir + "note.xml");
		//dir = ;
		//fileToDom(dir + "note.xml");
		System.out.println("done 1");
		
	}
}
