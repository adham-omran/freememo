(ns freememo.assistant-attachments-test
  "The composer's Attached Images as data: what the strip holds while images
   upload, what a send carries and restores, and which object URLs are still
   shown (plans/assistant-enable-attaching-images.md D10, D11, D15, D16)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [freememo.assistant-attachments :as attachments]))

(defn- strip [& specs]
  (reduce (fn [items [client-id url media-id]]
            (cond-> (attachments/add-uploading items client-id url)
              media-id (attachments/mark-uploaded client-id media-id)))
    [] specs))

(deftest an-attached-image-uploads-then-holds-its-media-id
  (let [items (attachments/add-uploading [] "a" "blob:a")]
    (is (= [{:client-id "a" :url "blob:a" :media-id nil}] items))
    (is (attachments/uploading? items))
    (is (= [] (attachments/media-ids items)))
    (let [done (attachments/mark-uploaded items "a" 12)]
      (is (not (attachments/uploading? done)))
      (is (= [12] (attachments/media-ids done))))))

(deftest a-removed-image-stays-removed-when-its-upload-finishes
  (let [items (-> (strip ["a" "blob:a"] ["b" "blob:b"])
                (attachments/remove-attachment "a")
                (attachments/mark-uploaded "a" 12)
                (attachments/mark-uploaded "b" 13))]
    (is (= ["b"] (mapv :client-id items)))
    (is (= [13] (attachments/media-ids items)))))

(deftest media-ids-keep-the-strip-order
  (is (= [3 1 2]
        (attachments/media-ids (strip ["x" "u1" 3] ["y" "u2" 1] ["z" "u3" 2])))))

(deftest the-upload-url-names-its-media-id
  (is (= 42 (attachments/url-media-id "/api/media/42")))
  (is (nil? (attachments/url-media-id "/elsewhere/42")))
  (is (nil? (attachments/url-media-id nil))))

(deftest a-send-needs-text-an-annotation-or-an-uploaded-image
  (testing "blank text and nothing else is no send"
    (is (not (attachments/sendable? "  " [] []))))
  (testing "text alone, or annotations alone, still send"
    (is (attachments/sendable? "hi" [] []))
    (is (attachments/sendable? "" [{:id 1}] [])))
  (testing "a blank text with an uploaded image is a send (D15)"
    (is (attachments/sendable? "" [] (strip ["a" "blob:a" 7]))))
  (testing "nothing goes out while an upload runs"
    (is (not (attachments/sendable? "hi" [] (strip ["a" "blob:a"]))))
    (is (not (attachments/sendable? "" [] (strip ["a" "blob:a" 7] ["b" "blob:b"]))))))

(deftest a-failed-send-puts-its-images-back-first
  (let [sent (strip ["a" "blob:a" 1] ["b" "blob:b" 2])
        attached-since (strip ["c" "blob:c"])]
    (is (= ["a" "b" "c"]
          (mapv :client-id (attachments/restore attached-since sent))))
    (testing "an image already back in the strip is not doubled"
      (is (= ["a" "b"] (mapv :client-id (attachments/restore sent sent)))))))

(deftest an-object-url-is-released-when-nothing-shows-it
  (let [items (strip ["a" "blob:a" 1] ["b" "blob:b" 2])
        echo {:id "send" :text "" :images (attachments/echo-images items)}]
    (testing "the strip and the echo both show their URLs"
      (is (= #{"blob:a" "blob:b"} (attachments/shown-urls items nil)))
      (is (= #{"blob:a" "blob:b"} (attachments/shown-urls [] echo))))
    (testing "a send moves the URLs from the strip to the echo: none is released"
      (is (empty? (attachments/urls-to-release
                    (attachments/shown-urls items nil)
                    (attachments/shown-urls [] echo)))))
    (testing "the stored row retires the echo: every URL is released"
      (is (= #{"blob:a" "blob:b"}
            (set (attachments/urls-to-release
                   (attachments/shown-urls [] echo)
                   (attachments/shown-urls [] nil))))))
    (testing "a removed thumbnail releases its URL alone"
      (is (= ["blob:a"]
            (attachments/urls-to-release
              (attachments/shown-urls items nil)
              (attachments/shown-urls (attachments/remove-attachment items "a") nil)))))))

(deftest each-thumbnail-and-remove-button-has-a-name
  (is (= "Attached image 1" (attachments/thumbnail-name 0)))
  (is (= "Remove attached image 2" (attachments/remove-name 1))))
