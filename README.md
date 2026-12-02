# Datová gramotnost – VYKEV 2026

Podklady k workshopu převedené z prezentace do **R Markdownu**, připravené pro RStudio a publikování na **GitHub Pages**. Struktura odpovídá postupu použitému v repozitáři [rvvz2025](https://github.com/manmatej/rvvz2025): editace `index.Rmd` → vygenerování `index.html` → zveřejnění z hlavní větve.

## Co je v projektu

- `index.Rmd` – **hlavní zdrojový soubor**, který upravujete v RStudiu. Obsahuje kapitoly prezentace i rozpracované ukázky R a QGIS.
- `index.html` – počáteční HTML náhled připravený pro GitHub Pages. **Po každé změně `index.Rmd` ho znovu vytvořte pomocí Knit.** Počáteční soubor byl vytvořen bez spuštění R: ukázkový kód se zobrazí, ale grafy z R se doplní až po prvním Knit.
- `styles.css` – vzhled stránky.
- `assets/chaloupky-logo.jpg` – logo převzaté z dodané prezentace.
- `materialy/` – původní prezentace a handout s QR odkazy.
- `vykev2026.Rproj` – projekt pro RStudio.
- `.nojekyll` – vypíná další zpracování souborů Jekyllem na GitHub Pages.

## 1. Otevření a úpravy v RStudiu

1. Rozbalte celý ZIP do jedné složky.
2. Otevřete v RStudiu soubor `vykev2026.Rproj`.
3. Pokud potřebujete, nainstalujte balíček `rmarkdown`:

   ```r
   install.packages("rmarkdown")
   ```

4. Otevřete `index.Rmd`, upravte Markdown či R kód a klikněte na **Knit**. Vznikne nebo se aktualizuje `index.html`.
5. Při dalším publikování nahrajte **upravený `index.Rmd` i vygenerovaný `index.html`** a případné doprovodné soubory.

V `index.Rmd` jsou příklady založené jen na základním R. Není nutné instalovat `ggplot2` ani `dplyr`.

> Pozor: Bez spuštění Knit zůstane na webu starší `index.html`, i když už jste `index.Rmd` změnili.

## 2. Publikování na GitHub Pages – stejné jako RVVZ 2025

1. Na GitHubu vytvořte **veřejný repozitář** (např. `vykev2026`).
2. Nahrajte do jeho kořene **obsah** rozbalené složky (ne složku jako další nadřazený adresář). V kořeni musí být `index.html`.
3. V repozitáři otevřete **Settings → Pages**.
4. V části **Build and deployment** nastavte **Deploy from a branch**, větev **main**, složku **/ (root)**, a potvrďte **Save**.
5. Pro repozitář `vykev2026` bude adresa přibližně `https://manmatej.github.io/vykev2026/`. Název v URL vždy odpovídá skutečnému názvu repozitáře.

Pro další aktualizace stačí upravit `index.Rmd`, kliknout na **Knit** a uložit změny na GitHub (commit + push). Není potřeba GitHub Actions ani Quarto.

## 3. Co je přidané oproti původní prezentaci

- Všechny odkazy ze snímků, **včetně odkazů skrytých v PDF** (elektřina, ČSÚ, ČHMÚ).
- Odkaz na sdílenou složku Google Drive a stažení původní prezentace i QR handoutu.
- Nové, označené kapitoly **R v datové gramotnosti** a **QGIS v datové gramotnosti** připravené k postupnému rozšiřování.
- Dva spustitelné R příklady s fiktivními/modelovými daty.

Doplnění mimo původní prezentaci (např. anonymizace údajů) jsou v textu výslovně označena. Než web zveřejníte, zkontrolujte aktuálnost odkazů a oprávnění ke sdílení materiálů na Google Drive.
