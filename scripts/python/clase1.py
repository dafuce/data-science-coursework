# Practica - Técnicas avanzadasde python para  
# Daniel Fuertes

import json
import os

os.chdir(os.path.dirname(os.path.abspath(__file__)))

countryjsonfile = open("country.json",'r')
countryjsoncontent = countryjsonfile.read()
countryjsonfile.close()
countriesContent = json.loads(countryjsoncontent)
print(json.dumps(countriesContent, indent=4))

laureatejsonfile = open("laureate.json",'r')
laureatejsoncontent = laureatejsonfile.read()
laureatejsonfile.close()
laureatesContent = json.loads(laureatejsoncontent)
#print(json.dumps(laureatesContent, indent=4))

prizejsonfile = open("prize.json",'r')
prizejsoncontent = prizejsonfile.read()
prizejsonfile.close()
prizesContent = json.loads(prizejsoncontent)
#print(json.dumps(prizesContent, indent=4))

import itertools

def partition(l, size) :
  it = iter(l)
  return iter( lambda : tuple ( itertools.islice(it, size)) , ())
  
def allCountries(countriesContent) :
    #print(countriesJsonContent)
    
    emptyDictionary = dict()
    emptyList = []
    lista = countriesContent.get("countries")[0]
    
    emptyList = list(lista)
    print(lista)
    
    
    print(emptyList[0])
    print(emptyList[1])
    #print(countriesContent.get("countries")[1])
    
    #print(emptyList[1])
    
allCountries(countriesContent)
