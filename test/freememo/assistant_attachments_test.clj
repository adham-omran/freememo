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

;; ── Checks before the upload (D12, D13, D14, D16) ───────────────────────────

(deftest an-image-type-goes-on-converts-or-is-refused
  (testing "PNG, JPEG, WebP and GIF go on as they are (D12)"
    (doseq [mime ["image/png" "image/jpeg" "image/webp" "image/gif"]]
      (is (= :as-is (attachments/type-decision mime)) mime)))
  (testing "AVIF needs conversion to WebP"
    (is (= :convert (attachments/type-decision "image/avif"))))
  (testing "SVG, BMP, TIFF and the rest are refused"
    (doseq [mime ["image/svg+xml" "image/bmp" "image/tiff" "image/heic" "text/plain" "" nil]]
      (is (= :refuse (attachments/type-decision mime)) (pr-str mime)))))

(deftest a-long-edge-over-2048-scales-to-2048
  (is (= [2048 512] (attachments/scaled-size 4000 1000)))
  (is (= [512 2048] (attachments/scaled-size 1000 4000)))
  (is (= [1365 2048] (attachments/scaled-size 2000 3000)))
  (testing "an image at or under the edge keeps its size"
    (is (nil? (attachments/scaled-size 2048 2048)))
    (is (nil? (attachments/scaled-size 800 600))))
  (testing "a thin image keeps at least one pixel"
    (is (= [2048 1] (attachments/scaled-size 100000 10)))))

(deftest a-converted-or-scaled-image-is-encoded-as-webp
  (is (not (attachments/reencode? :as-is nil)))
  (is (attachments/reencode? :convert nil))
  (is (attachments/reencode? :as-is [2048 512])))

(deftest an-image-over-10-mib-is-refused
  (is (not (attachments/too-large? (* 10 1024 1024))))
  (is (attachments/too-large? (inc (* 10 1024 1024)))))

(deftest a-fifth-image-is-refused
  (let [four (strip ["a" "u" 1] ["b" "u" 2] ["c" "u" 3] ["d" "u"])]
    (is (not (attachments/too-many? (pop four))))
    (is (attachments/too-many? four))
    (testing "an attach that fits joins the strip, one that does not leaves it as it was"
      (is (= 4 (count (attachments/admit (pop four) "e" "blob:e"))))
      (is (nil? (attachments/admit four "e" "blob:e"))))))

(deftest every-refusal-says-why
  (is (= "Attach a PNG, JPEG, WebP, GIF or AVIF image"
        (attachments/refusal-message {:reason :unsupported-type})))
  (is (= "This image is over 10 MiB"
        (attachments/refusal-message {:reason :too-large})))
  (is (= "This image is over 2.5 MiB"
        (attachments/refusal-message {:reason :too-large :limit (* 5 512 1024)})))
  (is (= "A message can hold at most 4 images"
        (attachments/refusal-message {:reason :too-many})))
  (is (= "Your storage is full"
        (attachments/refusal-message {:reason :over-quota})))
  (is (= "The image did not upload, try again"
        (attachments/refusal-message {:reason :upload-failed}))))

(deftest the-upload-endpoint-refusal-names-its-reason
  (is (= {:reason :over-quota} (attachments/upload-refusal "over-quota" nil)))
  (is (= {:reason :too-large :limit 1000}
        (attachments/upload-refusal "file-too-large" 1000)))
  (is (= {:reason :upload-failed} (attachments/upload-refusal nil nil)))
  (is (= {:reason :upload-failed} (attachments/upload-refusal "invalid-file-type" nil))))

(deftest a-paste-or-drop-attaches-files-and-leaves-text-alone
  (let [item (fn [kind mime] {:kind kind :type mime})]
    (testing "a pasted file attaches, and its type check runs after"
      (is (= [(item "file" "image/png") (item "file" "image/svg+xml")]
            (attachments/pasted-files
              [(item "string" "text/plain") (item "file" "image/png")
               (item "file" "image/svg+xml")]))))
    (testing "a paste of text alone is still a text paste"
      (is (empty? (attachments/pasted-files [(item "string" "text/plain")
                                             (item "string" "text/html")])))))
  (testing "a drag that carries files can drop, one of text alone does nothing new"
    (is (attachments/file-drag? ["text/uri-list" "Files"]))
    (is (not (attachments/file-drag? ["text/plain"])))
    (is (not (attachments/file-drag? nil)))))
