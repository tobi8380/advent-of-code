
input = "yygoyovgyovyorrrorvovyvrogvrroorrvvvoorgrorrrgyrryovyyovrygrooyvoroovyroyoovyvoovvrroyvrvyggrroyvyorvoyrvgrrvvrorroryrvorvovyyrgyorryovyvvryggyovvyvovvrvovovrgvrvgovoyrrrrrvovrgvyyogogorvvgrrvoyoyrvryyvyrroyvgvrvvvvrororrrryyrvvovyooooroygvrvrorvrvrvoogrryggovogvygrvvrgvoorvgyyyrgryvvovrgvoorrvgrgyvyvvovoroororvgorrgvgyorgovvovrovorvroovrgvyovorogvovrrovorvyoooorogoygvvvvvgvyrogovgyovgrrrgyvrrgovrrorogrrorvyrvoyovorvygroyrorrgyyyrogryvyvvrovgvorvggvoovgroooyrrvyggygoryroyvorrvyovorrovyvovogyvrrvyoorgovoyggygvgrrgrvrrorvrggyvovoyvyyryoyoovyryrvyorgrrrvvrvrvvoyyvrvvgoyvvoovrvvvvgvyvyovgvrooyoogvgoogvyoorvrvrgvrvorogovvvrogvvoyggvygroooyrrrgyrrooryoovrvoyggrygyoorgyyrvrrrvvogoroyovorgryrroorrooogvrogyyryrorrgrrvogoyooroogyroorvryrggoovorrvygvvrgogooryrvvrvrgggyovrggyooovrgoggrvoyooggrvoorvygyrryvrgoryooorvgrgogovgrvyyooogrorgoyoyyyryryvvyyvrrrogvygrrrvvrgvoorgrrrygvvroroovovryrgoryrgrrvoyvgvgvorovorvvyvgrryrrryoyvyoorrorogyovyovrrrgryvrrrroorvogvvvyvggovyyvro"

input = list(input)

m = {
    "r": 0,
    "o": 1,
    "y": 2,
    "g": 3,
    "b": 4,
    "v": 5
}

# We always start in red, so red is furthest at first,
# then the furthest is v and from v the furthest is still v as long as there are v's 
# then b is furthest and so on (reverse order of cyclic pattern)
d = {
    "r": 0,
    "v": 1,
    "b": 2,
    "g": 3,
    "y": 4,
    "o": 5
}

input.sort(key=lambda x: d[x])

pos = 0

for i, x in enumerate(input):
    k = m[x]
    s = pos % 6
    if s < k:
        # Jump up by difference
        pos += k - s
    else: # s >= k
        # First jump to 0, and then forward by k
        pos += (6 - s) + k

print(pos)