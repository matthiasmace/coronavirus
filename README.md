# EpiPredicc v0.1

Surveillance, estimation de Rt (méthode de Cori et al. 2013, fenêtre glissante, intervalle sériel incertain min/max), projections stochastiques à court terme (équations de renouvellement, 400 trajectoires, bandes 50/80/95 %), modèle SEIR (RK4), fiches épizooties OMSA et fiches épidémies historiques.

## Stack

- React 18 + Vite
- Recharts
- Tailwind CSS 3

## Développement

```bash
npm install
npm run dev
```

## Build

```bash
npm run build
```

Sortie dans `dist/`.

## Déploiement Netlify

Importer ce dépôt sur Netlify : `Add new site → Import an existing project → GitHub → epipredicc`.
Le `netlify.toml` configure déjà la commande de build (`npm run build`) et le dossier publié (`dist`).

## Avertissement

Outil pédagogique et de veille. Données JHU CSSE (via disease.sh v3) embarquées, fenêtre 27/10/2021 → 09/03/2023. Les projections sont des scénarios « que se passerait-il si », jamais des prédictions. Les R0 de littérature (épizooties) sont indicatifs.
