(in-package #:schema-protocol-xsd/tests)

;;; xsi:nil and vc:minVersion match by namespace URI, whatever the prefix (#8).

(defun %elem (xml)
  (xml-protocol:document-root-element (xml-protocol:decode xml)))

(defun %to-value (xml)
  (schema-protocol-xsd::elem-to-value (%elem xml)))

(deftest xsi-nil-any-prefix
  (ok (eq :null (%to-value
                 "<note xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:nil=\"true\"/>")))
  (ok (eq :null (%to-value
                 "<note xmlns:i=\"http://www.w3.org/2001/XMLSchema-instance\" i:nil=\"true\"/>")))
  (ok (eq :null (%to-value
                 "<note xmlns:i=\"http://www.w3.org/2001/XMLSchema-instance\" i:nil=\"1\"/>")))
  (ng (eq :null (%to-value
                 "<note xmlns:i=\"http://www.w3.org/2001/XMLSchema-instance\" i:nil=\"false\">x</note>"))))

(deftest xsi-nil-other-namespace-is-data
  (let ((v (%to-value "<note xmlns:x=\"urn:other\" x:nil=\"true\"/>")))
    (ok (hash-table-p v))
    (ok (equal "true" (gethash "@nil" v))))
  (let ((v (%to-value "<note nil=\"true\"/>")))
    (ok (hash-table-p v))
    (ok (equal "true" (gethash "@nil" v)))))

(deftest xsi-nil-instance-validates
  (let ((schema "<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\">
                   <xs:element name=\"bag\" type=\"bag\"/>
                   <xs:complexType name=\"bag\">
                     <xs:sequence>
                       <xs:element name=\"msg\" type=\"xs:string\"/>
                       <xs:element name=\"note\" type=\"xs:string\" nillable=\"true\"/>
                     </xs:sequence>
                   </xs:complexType>
                 </xs:schema>"))
    (ok (valid-instance-p
         schema
         "<bag xmlns:i=\"http://www.w3.org/2001/XMLSchema-instance\"><msg>a</msg><note i:nil=\"true\"/></bag>"))))

(deftest vc-min-version-any-prefix
  (flet ((version (attrs)
           (xsd-schema-version
            (parse-document
             (format nil "<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\" ~A/>" attrs)))))
    (ok (eq :1.1 (version "xmlns:vc=\"http://www.w3.org/2007/XMLSchema-versioning\" vc:minVersion=\"1.1\"")))
    (ok (eq :1.1 (version "xmlns:v=\"http://www.w3.org/2007/XMLSchema-versioning\" v:minVersion=\"1.1\"")))
    (ok (eq :1.0 (version "xmlns:v=\"urn:other\" v:minVersion=\"1.1\"")))))
