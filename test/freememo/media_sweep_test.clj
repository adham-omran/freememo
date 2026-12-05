(ns freememo.media-sweep-test
  "The reference scan of the media sweep, without a database
   (plans/assistant-enable-attaching-images/issues/11-delete-media-nothing-refers-to.md).
   The sweep reads the catalog and turns each column into one query. These
   tests check which columns it scans and which ids its pattern finds in the
   shapes the app writes. `media_sweep_db_test` runs the sweep against
   PostgreSQL."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.media-sweep :as sweep]))

(defn- column [table col type]
  {:table_name table :column_name col :data_type type})

(defn- scanned [columns]
  (set (map (juxt :table :column) (sweep/reference-scans columns))))

(deftest every-column-that-can-hold-a-reference-is-scanned
  (testing "an id column whose name ends in media_id"
    (is (= #{["topic_pins" "media_id"] ["occlusion_groups" "image_media_id"]
             ["card_versions" "score_clip_media_id"]}
          (scanned [(column "topic_pins" "media_id" "bigint")
                    (column "occlusion_groups" "image_media_id" "bigint")
                    (column "card_versions" "score_clip_media_id" "integer")
                    (column "topic_pins" "topic_id" "bigint")]))))
  (testing "every text and JSON column, whatever its name"
    (is (= #{["topics" "content"] ["undo_log" "snapshot"] ["assistant_runs" "request_snapshot"]
             ["kg_questions" "prompt"] ["comprehension_scans" "note"]}
          (scanned [(column "topics" "content" "text")
                    (column "undo_log" "snapshot" "jsonb")
                    (column "assistant_runs" "request_snapshot" "json")
                    (column "kg_questions" "prompt" "character varying")
                    (column "comprehension_scans" "note" "character")]))))
  (testing "an array of ids under a media_ids name, and any array as text"
    (let [scans (sweep/reference-scans [(column "notes" "image_media_ids" "ARRAY")
                                        (column "topics" "aliases" "ARRAY")])]
      (is (= #{["notes" "image_media_ids"] ["topics" "aliases"]}
            (set (map (juxt :table :column) scans))))
      (is (str/includes? (first (:sql (first scans))) "unnest(t.\"image_media_ids\")"))
      (is (str/includes? (first (:sql (second scans))) "regexp_matches"))))
  (testing "not bytes, timestamps or the media table itself"
    (is (= #{}
          (scanned [(column "topic_files" "file_data" "bytea")
                    (column "topics" "created_at" "timestamp without time zone")
                    (column "media" "id" "bigint")
                    (column "media" "source_url" "text")
                    (column "media_orphan_marks" "media_id" "bigint")])))))

(deftest a-scan-is-one-query-per-column
  (let [[id-scan text-scan] (sweep/reference-scans
                              [(column "topic_pins" "media_id" "bigint")
                               (column "topics" "content" "text")])]
    (is (str/includes? (first (:sql id-scan)) "FROM \"topic_pins\""))
    (is (str/includes? (first (:sql text-scan)) "FROM \"topics\""))
    (is (= [sweep/reference-pattern sweep/reference-pattern] (rest (:sql text-scan)))
        "the pattern is a parameter, not SQL text")))

(defn- ids-in [s]
  (sweep/ids-in-text s))

(deftest the-pattern-finds-each-shape-the-app-writes
  (testing "an /api/media URL in HTML"
    (is (= #{12 7} (ids-in "<p><img src=\"/api/media/12\"> and <img src='/api/media/7' width=\"300\"></p>"))))
  (testing "a request snapshot's image_url part"
    (is (= #{4100} (ids-in "{\"type\": \"image_url\", \"image_url\": {\"url\": \"/api/media/4100\"}}"))))
  (testing "score geometry and other JSON keys that end in media-id or media_id"
    (is (= #{5 6 9}
          (ids-in "{\"rects\": [{\"media-id\": 5}, {\"media-id\": 6}], \"topic_pins/media_id\": 9}"))))
  (testing "a list of ids under a media-ids key"
    (is (= #{1099511627777 3 4} (ids-in "{\"image-media-ids\": [1099511627777, 3, 4]}"))))
  (testing "an id that is not a media reference"
    (is (= #{} (ids-in "{\"id\": 5, \"topic_id\": 6, \"url\": \"/api/topics/7\"}"))))
  (testing "a number too long for bigint is never cast whole"
    (is (every? #(< % Long/MAX_VALUE) (ids-in "/api/media/123456789012345678901234")))))
