;;; seeders.el --- Seed initial sample image post -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)
(require 'laravel-model)
(require 'laravel-storage)

(defconst gallery--sample-svg
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"240\" height=\"140\" viewBox=\"0 0 240 140\">
  <rect width=\"240\" height=\"140\" fill=\"#1e293b\" rx=\"10\"/>
  <text x=\"120\" y=\"76\" text-anchor=\"middle\" fill=\"#e2e8f0\" font-size=\"18\" font-family=\"sans-serif\">laravel-elisp</text>
</svg>"
  "Minimal valid SVG asset for seeded gallery post.")

(defun gallery-seed-sample (_app)
  "Seed one sample image post if table is empty."
  (unless (laravel-exists-p (image-post-query))
    (let ((rel "uploads/welcome-sample.svg"))
      (laravel-storage-put rel gallery--sample-svg 'public)
      (image-post-create
       (list :title "Welcome to Image Board"
             :author "System"
             :caption "Upload PNG, JPEG, GIF, WebP, or SVG images via multipart/form-data."
             :image_path rel
             :original_name "welcome-sample.svg"
             :mime_type "image/svg+xml"
             :file_size (length gallery--sample-svg)
             :likes 1)))))

(defun gallery-seeders ()
  "Return list of gallery application seeders."
  (list #'gallery-seed-sample))

(provide 'gallery-seeders)
;;; seeders.el ends here
