(ns cch.usage-model-context
  "Pure identity keys tying numerical validation to model and data bounds.
  These identify the calculation; a true validation flag alone is not proof
  that a posterior belongs to the parameters/profile requested by a caller."
  (:import (java.security MessageDigest)
           (java.nio.charset StandardCharsets)))

(defn model-key
  [params profile zone spec & {:keys [law] :or {law :compound-poisson-exponential}}]
  {:law law :parameters (select-keys params [:c :kappa :pi :s :h])
   :profile (vec profile) :zone-id (.getId ^java.time.ZoneId zone) :spec spec})

(defn input-context
  "Prefer the source adapter's explicit :input-key (cursor/prefix/version).
  Otherwise hash the complete canonical contract, including raw readings and
  diagnostic input accounting. Bounds are always explicit and separate."
  [data bounds]
  {:data-key (or (:input-key data)
                 {:algorithm :sha256
                  :digest (let [bytes (.digest (MessageDigest/getInstance "SHA-256")
                                              (.getBytes (pr-str data) StandardCharsets/UTF_8))]
                            (apply str (map #(format "%02x" (bit-and (int %) 0xff)) bytes)))})
   :bounds bounds})
