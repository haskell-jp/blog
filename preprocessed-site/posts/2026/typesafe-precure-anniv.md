---
title: タイプセーフプリキュア！ v0.1.0.0 から 10年の月日が流れました
subHeading:
headingBackgroundImage: ../img/background.png
headingDivClass: post-heading
author: YAMAMOTO Yuji
postedBy: <a href="http://the.igreque.info/">YAMAMOTO Yuji(@igrep)</a>
date: December 11, 2026
tags:
...
---

この記事は[Haskell Advent Calendar 2026](https://qiita.com/advent-calendar/2026/haskell)の11日目の記事です。

⚠️ すみません、諸般の事情により未完成ですが日付を間に合わせるため一旦公開します。「hoge」と書かれている箇所は未完成です。

ふと気付けば、私が[2016年に「タイプセーフプリキュア！」のバージョン 0.1.0.0をリリース](https://hackage.haskell.org/package/typesafe-precure-0.1.0.0)してから今日でちょうど10年経ちました[^package-name]。というわけでこの記事ではこの10年間におけるプリキュアの設定の変化や、それらを「タイプセーフプリキュア！」がどのように表現することで対応してきたか振り返ってみたいと思います。

なお、「タイプセーフプリキュアってなに？」という方は[【非プログラマー向け】今更ながら「タイプセーフプリキュア！」はじめプリキュア実装について紹介](https://zenn.dev/igrep/articles/2022-10-precure)をご覧ください。

[^package-name]: パッケージ名としては「typesafe-precure」ですが、記事中では「タイプセーフプリキュア！」、あるいは感嘆符を省略して「タイプセーフプリキュア」と表記します。

# 「魔法つかいプリキュア！」まで: v0.1.0.0 基礎作り

今から10年前、「魔法つかいプリキュア！」が人気を博していた2016年12月11日に「タイプセーフプリキュア！」の最初のバージョンをリリースしました。「魔法つかいプリキュア！」はシリーズを通しても珍しく、普段の変身フォームに複数のパターンがある、という設定でした[^happiness-charge]。「これだけ複雑で珍しい設定を表現できれば、他のケースもだいたい対応できるだろう」と考え、最初に「魔法つかいプリキュア！」の実装に取り組んだのは今でも覚えています。

[^happiness-charge]: 今思い起こせば「ハピネスチャージプリキュア！」のフォームチェンジ（「チェリーフラメンコ」、「シャーベットバレエ」など）も近いのでは？という気もしてきますが、当時はそこまで考えが及びませんでした。詳しくはもう忘れてしまいましたが、恐らく各種プリカードを型として定義すれば実装できるでしょうし、気が向いたらやってみるのもよいでしょう。

そうした目論見が功を奏し[^hindsight]、「プリキュアに変身するキャラクターや変身アイテムなど一つ一つに対して型を定義し、それらの組み合わせで発動する変身や浄化技を定義する」という、今でも通じる「タイプセーフプリキュア！」の基本的な設計がこの時点で確立されました。詳細は下記の記事で解説しています:

[^hindsight]: まあ、他のシリーズから始めたとしても多分同じような設計になってはいたと思いますが...。

[「タイプセーフプリキュア！」を支える技術 #Haskell - Qiita](https://qiita.com/igrep/items/5496fa405fae00b5a737)

その後v0.7.0.1において、[タイプセーフプリキュア！を支える技術 その2](/posts/2017/typesafe-precure2.html)で紹介したような大きな設計変更をすることになりましたが、本記事の主題である「プリキュアの設定の変化への対応」には当たらないので省略します。

# 「スター☆トゥインクルプリキュア」 装着したりしなかったり

2019年放送開始の「スター☆トゥインクルプリキュア」では、演出上は地味ながらその後も度々現れる、当時の「タイプセーフプリキュア！」の設計では正しく表現できない設定が登場しました。[具体的に言及している箇所](https://ja.wikipedia.org/w/index.php?title=%E3%82%B9%E3%82%BF%E3%83%BC%E2%98%86%E3%83%88%E3%82%A5%E3%82%A4%E3%83%B3%E3%82%AF%E3%83%AB%E3%83%97%E3%83%AA%E3%82%AD%E3%83%A5%E3%82%A2&oldid=112089209#%E3%82%AD%E3%83%A5%E3%82%A2%E3%82%B3%E3%82%B9%E3%83%A2)をWikipediaから引用しましょう。キュアコスモの技についての記述です。読者のみなさんは読み取れるでしょうか？

hoge: reset されているようなので dl, dt, dd のスタイルを設定する

<blockquote>
<dl>
  <dt>個人技</dt>
  <dd>
    <dl>
      <dt>プリキュア・コスモ・シャイニング</dt>
      <dd>
        レインボーパフュームを使って放つキュアコスモの個人技。レインボーパフュームを召喚し、「**レインボーパフューム！行くニャン♡**」と唱えてパフュームを青く輝かせ足元に青い三角のフィールドを作り、トリガーを引いて「**プリキュア！コスモシャイニング！**」と叫んで青い光の香水を放ち敵にあびせ相手を怯ませる技。
      </dd>
    </dl>
  </dd>
  <dt>浄化技</dt>
  <dd>
    <dl>
      <dt>プリキュア・レインボー・スプラッシュ</dt>
      <dd>
        レインボーパフュームを使って放つキュアコスモの浄化技。レインボーパフュームを召喚し、「**レインボーパフューム！行くニャン♡**」と唱えてプリンセススターカラーペンをセットした後、「**プリンセススターカラーペン！(星座名)！**」と叫び「**クルクルチャージ！**」と言いながらパフュームの上部分を回しパワーを溜める。その後、トリガーを引きウインクしながら、「**プリキュア！レインボースプラッシュ！**」と叫んで虹色の光の香水を放ち敵に当てたあと、星座のマークと共に対象を浄化する技。ペンによってビームを纏っている光の色と当たった後のマークが変わる。映画版ではおとめ座ドレスの状態で放ち、チョップを倒す。放つ時に光線が乙女の様な姿となる。
      </dd>
    </dl>
  </dd>
</dl>
</blockquote>

... おわかり頂けたでしょうか？そう、「プリキュア・レインボー・スプラッシュ」ではレインボーパフュームにプリンセススターカラーペンをセットする必要があるのに対し、「プリキュア・コスモ・シャイニング」ではレインボーパフュームにプリンセススターカラーペンをセットしなくても良いのです。つまり、同じレインボーパフュームを使う技でも、技の種類によって別のアイテムを装着したり装着しなかったりする、という設定となっていたのです。

hoge
これは、当時

https://github.com/igrep/typesafe-precure/blob/master/CHANGELOG.md#0801

# 「トロピカル～ジュ！プリキュア」 v0.8.0.1 毎回変わる台詞への対応

hoge

# 「名探偵プリキュア！」 v0.13.0.1 意外とややこしいマコトジュエル

hoge

https://github.com/igrep/typesafe-precure/blob/master/src/ACME/PreCure/Textbook/GoPrincess/Profiles.hs#L120-L135

https://github.com/igrep/typesafe-precure/blob/6e2484c8b1f90bbf8373fc526ad5f69658638c00/src/ACME/PreCure/Textbook/StarTwinkle/Profiles.hs#L95

https://github.com/igrep/typesafe-precure/blob/6e2484c8b1f90bbf8373fc526ad5f69658638c00/src/ACME/PreCure/Textbook/TropicalRouge/Profiles.hs#L146-L150

https://github.com/igrep/typesafe-precure/blob/master/src/ACME/PreCure/Textbook/YouAndIdol/Profiles.hs#L78-L82

https://github.com/igrep/typesafe-precure/blob/6e2484c8b1f90bbf8373fc526ad5f69658638c00/src/ACME/PreCure/Textbook/StarDetective/Profiles.hs#L107-L118

# 「名探偵プリキュア！」 v0.13.0.1 型としても値としても偽名を名乗れる: `ViewPatterns`

hoge

# 未だに残る問題

https://github.com/igrep/typesafe-precure/issues/62

# 今後

hoge

Leanに移植する？
