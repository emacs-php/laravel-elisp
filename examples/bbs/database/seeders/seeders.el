;;; seeders.el --- Seed default boards and starter threads -*- lexical-binding: t; -*-

;;; Code:

(require 'laravel-db)
(require 'laravel-model)
(require 'bbs-actions)

(defun bbs-seed-boards (_app)
  "Seed initial boards and welcome threads."
  (unless (laravel-exists-p (board-query))
    (let ((emacs-board (board-create '(:slug "emacs"
                                       :name "Emacs板"
                                       :description "Emacs・Elisp・laravel-elisp総合"
                                       :default_name "名無しさん＠お腹いっぱい。")))
          (_news-board (board-create '(:slug "news"
                                       :name "ニュース速報"
                                       :description "技術ニュース・リリース情報"
                                       :default_name "番組の途中ですがアフィサイトへの転載は禁止です")))
          (_vip-board (board-create '(:slug "vip"
                                      :name "なんでもVIP"
                                      :description "雑談・実況・なんでもあり"
                                      :default_name "以下、VIPがお送りします"))))
      (let ((th (bbs-create-thread
                 emacs-board
                 "【laravel-elisp】Emacs上で動くフルスタックフレームワーク Part1"
                 "Taylor#elisp"
                 ""
                 "1乙！\nEmacs Lisp でスレッドフロート掲示板を作ってみた。\n>>1 へのアンカーや sage 機能も動きます。"
                 "127.0.0.1")))
        (bbs-post-reply emacs-board th "" "sage" ">>1\nおつ！sageテスト" "127.0.0.1")))))

(defun bbs-seeders ()
  "Return list of BBS seeders."
  (list #'bbs-seed-boards))

(provide 'bbs-seeders)
;;; seeders.el ends here
