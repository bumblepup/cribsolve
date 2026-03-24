import sys

def shuffle(seed):
    deck = list("AAAA22223333444455556666777788889999TTTTJJJJQQQQKKKK")
    for i in range(51):
        seed, idx = nextrand(seed, 0, 51-i)
        deck[51-i], deck[idx] = deck[idx], deck[51-i]
    return deck

def genseed(seed):
    seed ^= seed >> 33
    seed *= 18397679294719823053
    seed ^= seed >> 33
    seed *= 14181476777654086739
    seed ^= seed >> 33
    val1 = seed
    seed ^= seed >> 33
    seed *= 18397679294719823053
    seed ^= seed >> 33
    seed *= 14181476777654086739
    seed ^= seed >> 33
    val2 = seed
    return val1, val2

def nextrand(seed, min, max):
    val1, val2 = seed
    val1 ^= val1 << 23
    val1 ^= val1 >> 17
    val1 ^= val2
    val1 ^= val2 >> 26
    return (val2, val1), min + ((val1 + val2) % (max - min))

if __name__ == "__main__":
    print(shuffle(genseed(int(sys.argv[1]))))