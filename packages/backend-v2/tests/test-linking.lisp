(in-package #:hemis-v2/tests)

(in-suite linking-tests)

(test parse-note-links
  (let ((content "Check out [[My Note]id://123] and [[Another Note]id://456]"))
    (let ((links (hemis-v2.notes:parse-note-links content)))
      (is (= 2 (length links)))
      (is (= 123 (getf (first links) :id)))
      (is (string= "My Note" (getf (first links) :title)))
      (is (= 456 (getf (second links) :id))))))

(test create-link
  (hemis-v2.notes:init-database ":memory:")
  (let ((note1 (hemis-v2.notes:create-note :title "Note 1" :content "First"))
        (note2 (hemis-v2.notes:create-note :title "Note 2" :content "Second")))
    (is-true (hemis-v2.notes:create-link
              (hemis-v2.notes:note-id note1)
              (hemis-v2.notes:note-id note2)))
    (let ((links (hemis-v2.notes:get-links (hemis-v2.notes:note-id note1))))
      (is (= 1 (length links)))
      (is (= (hemis-v2.notes:note-id note2) (first links)))))
  (hemis-v2.notes:close-database))

(test get-backlinks
  (hemis-v2.notes:init-database ":memory:")
  (let ((target (hemis-v2.notes:create-note :title "Target" :content "Target note"))
        (source1 (hemis-v2.notes:create-note :title "Source 1" :content "First source"))
        (source2 (hemis-v2.notes:create-note :title "Source 2" :content "Second source")))
    (hemis-v2.notes:create-link (hemis-v2.notes:note-id source1) (hemis-v2.notes:note-id target))
    (hemis-v2.notes:create-link (hemis-v2.notes:note-id source2) (hemis-v2.notes:note-id target))
    (let ((backlinks (hemis-v2.notes:get-backlinks (hemis-v2.notes:note-id target))))
      (is (= 2 (length backlinks)))))
  (hemis-v2.notes:close-database))

(test update-note-links
  (hemis-v2.notes:init-database ":memory:")
  (let ((note1 (hemis-v2.notes:create-note :title "Note 1" :content "Content 1"))
        (note2 (hemis-v2.notes:create-note :title "Note 2" :content "Content 2"))
        (source (hemis-v2.notes:create-note
                 :title "Source"
                 :content (format nil "See [[Note 1]id://~A]"
                                  (hemis-v2.notes:note-id
                                   (hemis-v2.notes:create-note :title "Temp" :content "Temp"))))))
    (let ((content (format nil "See [[Note 1]id://~A] and [[Note 2]id://~A]"
                           (hemis-v2.notes:note-id note1)
                           (hemis-v2.notes:note-id note2))))
      (hemis-v2.notes:update-note (hemis-v2.notes:note-id source) :content content)
      (hemis-v2.notes:update-note-links (hemis-v2.notes:note-id source))
      (let ((links (hemis-v2.notes:get-links (hemis-v2.notes:note-id source))))
        (is (>= (length links) 2)))))
  (hemis-v2.notes:close-database))

(test format-note-link
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note :title "Test" :content "Content")))
    (let ((link (hemis-v2.notes:format-note-link note)))
      (is (search "[[Test]" link))
      (is (search "id://" link))))
  (hemis-v2.notes:close-database))
