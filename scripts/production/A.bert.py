import sentence_transformers
import numpy as np

from sentence_transformers import SentenceTransformer, util

# chargement modèle
modele = SentenceTransformer("dangvantuan/sentence-camembert-large")

# Sécurité pour éviter l'erreur index 514 out of bounds
modele.max_seq_length = 510

# fonction d'encodage des phrases
def embedding_text(data, progress=True, norm=True, tens=False, batch=32):
  res=modele.encode_query(
    data,
    show_progress_bar=progress, 
    normalize_embeddings=norm,
    convert_to_tensor=tens,
    batch_size=batch
    )
  return res
  
# fonction de renvoi de la dissimilarité la plus faible dans chaque paragraphe
def semantic_search(corpus, requete, batch = 32):
  # si corpus = NA
  if isinstance(corpus, str):
    corpus = [corpus]
  else:
    corpus = ["" if x is None else str(x) for x in corpus]

    # si pb de format des requêtes
    if isinstance(requete, str):
        requete = [requete]
    else:
        requete = [str(q) for q in requete]
  
  # encodage de la requête à comparer
  emb = embedding_text(requete, tens=True progress=False)
  
  # encodage des données
  emb_corpus = embedding_text(corpus, tens=True batch=batch)
  
  # score de similarité
  scores = util.dot_score(emb, emb_corpus)
  
  # on prend le max
  scores_max = scores.max(dim=0).values
  
  return scores_max.cpu().numpy()



