# How many Hiraeth bombs the war council gives for the quartermaster's ledger.
LEDGER_REWARD_BOMBS <- 5L

# The errand quests. See quest-errand.R for what each field means. Locations are
# points of interest from pois.csv, and items are in items.R.
#
# The first four are in the mountains of Yr Eryri, reached over the bridge once
# the gargoyles' gate is open. The last two are in the Imperial camp.
ERRAND_SPECS <- list(

  # ---- Cwm Idwal: a courier errand to Caernarfon and back --------------------
  list(
    name   = "The drover's letter",
    giver  = "Cwm Idwal",
    intro  = c(
      paste(
        "A man in a sheepskin cloak crouches in the lee of a boulder, trying to coax a fire",
        "from damp heather. He looks up at you with relief."
      ),
      paste(
        "'Aeriaid! Thank the saints. Si\u00f4n the drover, out of Hafod. They say no bird has",
        "flown over this water since Prince Idwal was drowned in it by his own foster-father,",
        "and I believe it. Even the crows go round.'"
      ),
      paste(
        "'I'm snowed in until the pass clears, and I owe a letter and a debt to Gruffydd Ddu, a",
        "merchant in Caernarfon. If you're passing that way, take him this and bring back his",
        "answer. I'll pay what I can.'"
      )
    ),
    gives    = "Sealed letter",
    reminder = paste(
      "'Gruffydd Ddu, in Caernarfon,' says Si\u00f4n, blowing on his hands. 'A letter, and an",
      "answer. Don't let the damp get at it.'"
    ),
    finished = paste(
      "Si\u00f4n has his fire going at last, and is humming over a pot that smells of onions.",
      "He raises a hand to you."
    ),
    steps = list(
      list(
        kind    = "deliver", poi = "Caernarfon City",
        needs   = "Sealed letter", gives = "Merchant's reply",
        journal = paste(
          "Si\u00f4n the drover at Cwm Idwal gave me a sealed letter for Gruffydd Ddu, a",
          "merchant in Caernarfon City."
        ),
        text    = c(
          paste(
            "You find Gruffydd Ddu in the market, a stooped, ink-stained man haggling over",
            "salvaged pots among stalls of refugees selling their last possessions. He breaks",
            "the seal, reads, and groans."
          ),
          paste(
            "'Si\u00f4n. He owes me for forty sheep, and he sends me verse.' He scratches a few",
            "lines on the back of the page and thrusts it at you. 'Tell him the debt is",
            "forgiven, if he stops writing poetry. No, tell him it is half forgiven.'"
          )
        )
      ),
      list(
        kind    = "deliver", poi = "Cwm Idwal", needs = "Merchant's reply",
        journal = paste(
          "Gruffydd Ddu in Caernarfon gave me a reply. I must take it back to Si\u00f4n the",
          "drover at Cwm Idwal."
        ),
        text    = c(
          paste(
            "Si\u00f4n reads the scrawl by the light of his fire, and laughs until he coughs.",
            "'Half! The old miser. Half is more than I hoped.'"
          ),
          "He counts coins into your palm. 'For your trouble, Aeriaid, and your boots.'"
        )
      )
    ),
    reward = 45,
    done   = paste(
      "I carried letters between Si\u00f4n the drover at Cwm Idwal and a merchant in",
      "Caernarfon, and was paid for my trouble."
    )
  ),

  # ---- Dinas Emrys: hunt afanc in the camp, then report back ---------------------------
  list(
    name   = "The red and the white",
    giver  = "Dinas Emrys",
    intro  = c(
      paste(
        "An old man in a patched green cloak sits on a stone beside the pool, feeding twigs to",
        "a small fire that burns without smoke. He does not look round as you approach."
      ),
      paste(
        "'Emrys, they call me, after the hill, though I was Myrddin once, and other things",
        "before that. Do you know the story? A king tried to build a tower here, and each",
        "night the walls fell. A boy told him to dig, and beneath the foundations, in this",
        "pool, two dragons lay sleeping: one red, one white.'"
      ),
      paste(
        "'They are stirring. The war has frightened the whole land, and the afanc have",
        "heard the dragons dream. They are the old mud-lurkers, and they are swarming in the",
        "churned marshes of the Imperial camp to the east, where the Empire's wagons have",
        "stirred up the silt. If they reach the pool, the dragons wake, and I doubt Gwynedd",
        "or the Empire will survive it. Hunt them for me, Aeriaid. Three afanc, in the mud",
        "of the camp. Then come back, and I shall pay you what an old hermit has.'"
      )
    ),
    reminder = paste(
      "'Three afanc,' says Emrys, without turning. 'In the mud of the camp, to the east.",
      "They lie still and wait for the careless. The pool is restless. Do hurry.'"
    ),
    finished = paste(
      "Emrys nods to you from beside the pool. The water is perfectly still, and so, for the",
      "moment, is the whole hill."
    ),
    steps = list(
      list(
        kind    = "defeat", enemy = "^Afanc$", count = 3L,
        journal = paste(
          "Emrys at Dinas Emrys fears the afanc swarming in the mud of the Imperial camp, to the",
          "east, will wake the sleeping dragons. I must defeat three afanc, then return to him."
        ),
        text    = paste(
          "That is the third. Far to the north-west you feel it, a settling in the ground, like",
          "a great sleeper turning over. Return to Emrys at Dinas Emrys."
        )
      ),
      list(
        kind    = "visit", poi = "Dinas Emrys",
        journal = "I have defeated three afanc. I must report back to Emrys at Dinas Emrys.",
        text    = c(
          paste(
            "Emrys listens with his eyes closed. 'Yes... I feel it too. The pool is quiet, and",
            "the dragons turn in their sleep.'"
          ),
          paste(
            "He presses a leather purse into your hand. 'Red and white. When the war is done,",
            "you will want to know which wakes first. I shall not tell you. It is more fun",
            "that way.'"
          )
        )
      )
    ),
    reward = 70,
    done   = paste(
      "I slew three afanc in the mud of the Imperial camp for Emrys, and the dragons beneath",
      "Dinas Emrys sleep on. He paid me for it."
    )
  ),

  # ---- Tryfan: fetch two harp parts from the Imperial camp --------------------------------
  list(
    name   = "A harp for the hills",
    giver  = "Tryfan",
    intro  = c(
      paste(
        "A woman in a threadbare blue cloak sits on a flat rock between the great stones,",
        "a shattered frame of wood and brass pins in her lap. She is humming, tunelessly,",
        "and stops when she sees you."
      ),
      paste(
        "'Branwen, bard of Ogwen,' she says. 'You've come to leap from Adam to Eve, I",
        "suppose. The brave do, for luck. I'd have leapt myself, once, if I'd had a harp to",
        "carry me down again.' She lifts the wreckage. 'Imperial soldiers broke it for",
        "kindling.'"
      ),
      paste(
        "'I can mend it, with good gut strings and a rowan shaft for the neck. But the Empire",
        "took every good instrument in the north to its camp in the north-east, and carts",
        "of strings with them. At Tomen y Mur they pile the loot on wagons. And at Caerhun",
        "they keep pikes, and the best pike shafts are rowan. Bring me strings and a shaft,",
        "Aeriaid, and I will pay you what a lord's patronage left me, and with a song.'"
      )
    ),
    reminder = paste(
      "'Strings from the loot wagons at Tomen y Mur,' says Branwen, 'and a rowan shaft from",
      "the armoury at Caerhun. Both in the camp. A dangerous road, I know. I'll be here,",
      "humming badly.'"
    ),
    finished = paste(
      "Branwen plays softly on her mended harp as you pass. The notes seem to hang among the",
      "stones, long after her fingers have left the strings."
    ),
    steps = list(
      list(
        kind    = "collect", poi = "Tomen y Mur", gives = "Harp strings",
        journal = paste(
          "Branwen the bard on Tryfan needs strings and rowan wood to mend her harp, and the",
          "Empire has taken both to its camp. First, I must find harp strings among the loot",
          "wagons at Tomen y Mur."
        ),
        text    = paste(
          "Among the supply wagons you find the looted instruments of half the north, piled",
          "like firewood: fiddles, a crwth, a broken harp or two. In a crate of spare parts",
          "you find a coil of fine gut strings wrapped in cloth, and slip them into your pack",
          "while the guards argue over dice."
        )
      ),
      list(
        kind    = "collect", poi = "Caerhun", gives = "Rowan wood",
        journal = paste(
          "I have harp strings. Now I must find a rowan shaft for the harp's neck in the",
          "armoury at Caerhun."
        ),
        text    = paste(
          "In the armoury, behind a rack of pikes, you find the spare shafts, split from",
          "young rowan, pale and straight. You choose the best and strip off the iron head",
          "with your knife. It smells sweet, like apples, and it is not meant for killing."
        )
      ),
      list(
        kind    = "deliver", poi = "Tryfan", needs = c("Harp strings", "Rowan wood"),
        journal = paste(
          "I have the strings and the rowan shaft from the camp. I must take them back to",
          "Branwen the bard on Tryfan."
        ),
        missing = paste(
          "'You have not got both,' says Branwen kindly. 'Strings from Tomen y Mur, and rowan",
          "from Caerhun. I cannot mend a harp with hope.'"
        ),
        text    = c(
          paste(
            "Branwen's fingers fly. She shaves the rowan, pins the strings, and tunes each one",
            "with a tilt of her head. Then she plays."
          ),
          paste(
            "The notes roll down the ridge and come back from the far cliffs, and it seems",
            "that the very stones are listening. When she finishes she is crying a little,",
            "and laughing. She presses a purse into your hand. 'A lord's gold, and a bard's",
            "thanks. The gold is the lesser part.'"
          )
        )
      )
    ),
    reward = 90,
    done   = paste(
      "I fetched harp strings from Tomen y Mur and a rowan shaft from Caerhun, in the",
      "Imperial camp, and Branwen mended her harp and paid me."
    )
  ),

  # ---- The Wyddfa barrow: recover stolen grave goods from two places ------------
  list(
    name   = "The barrow's plunder",
    giver  = "The Wyddfa Mountain barrow",
    intro  = c(
      paste(
        "The cairn's entrance is a low black slot between two leaning slabs, and from it",
        "drifts a cold that has nothing to do with the mountain air. A figure stands in the",
        "mouth of it: tall, thin, half see-through, leaning on a shepherd's crook that casts",
        "no shadow."
      ),
      paste(
        "'I keep the cairn,' it says, in a voice like wind in a gully. 'Rhita Gawr lies here,",
        "the giant who made a cloak of the beards of kings. A hero killed him on this",
        "mountain, they say, and I have kept his rest ever since.'"
      ),
      paste(
        "'Raiders broke in before the battle and stole two things from beside him: his gold",
        "torc and the boss of his great shield. A giant without his treasure does not rest,",
        "Aeriaid, and the Cawr of the mountain stir with him. I felt the torc go south, to the",
        "dark of the Ogofau caves, and the shield boss to where copper was smelted, at",
        "Copperopolis. Bring both back, and I will give you the raiders' coin, which they",
        "dropped as they fled.'"
      )
    ),
    reminder = paste(
      "'The torc, from the Ogofau caves,' breathes the keeper. 'The shield boss, from",
      "Copperopolis. He is restless, Aeriaid. Do not be long.'"
    ),
    finished = paste(
      "The keeper of the cairn inclines its head to you from the shadow of the entrance. The",
      "cold in the air has softened, just a little."
    ),
    steps = list(
      list(
        kind    = "collect", poi = "Ogofau caves", gives = "Gold torc",
        journal = paste(
          "The keeper of the Wyddfa barrow wants the giant's stolen treasure returned. First,",
          "I must find the gold torc in the Ogofau caves."
        ),
        text    = paste(
          "In a crevice behind a heap of looted ore, something glints dully: a heavy, twisted",
          "collar of gold, far too large for a man's neck. You wrap it carefully in cloth. It",
          "is cold to the touch, like a handful of snow."
        )
      ),
      list(
        kind    = "collect", poi = "Copperopolis", gives = "Shield boss",
        journal = "I have the gold torc. Now I must find the giant's shield boss at Copperopolis.",
        text    = paste(
          "Among the cold furnaces of Copperopolis, in the ashes of a smelter, lies a round",
          "dome of bronze the size of a dinner plate, engraved with spirals. It is the boss of",
          "a giant's shield, and far heavier than it looks."
        )
      ),
      list(
        kind    = "deliver", poi = "The Wyddfa Mountain barrow",
        needs   = c("Gold torc", "Shield boss"),
        journal = paste(
          "I have the torc and the shield boss. I must return them to the keeper of the",
          "Wyddfa barrow."
        ),
        missing = paste(
          "'Both,' breathes the keeper of the cairn. 'The torc and the boss. A giant will not",
          "rest for half his treasure.'"
        ),
        text    = c(
          paste(
            "You lay the torc and the shield boss inside the barrow's mouth, in the darkness.",
            "The keeper bows its head. Somewhere deep in the stone, something very large sighs,",
            "and is still. 'Rest,' the keeper whispers. 'Rest.'"
          ),
          "At your feet lies a scatter of coins, the raiders' dropped plunder. You gather it."
        )
      )
    ),
    reward = 120,
    done   = paste(
      "I returned Rhita Gawr's torc and shield boss to his barrow, and the giant rests again.",
      "The keeper gave me the raiders' coin."
    )
  ),

  # ---- Tomen y Mur: carry a stolen ledger across the map ------------------------
  list(
    name   = "The quartermaster's ledger",
    giver  = "Tomen y Mur",
    intro  = c(
      paste(
        "In the lee of the old fort's tower, half hidden between two supply wagons, a woman",
        "in a stolen Imperial coat leans against a wheel, one hand pressed to a dark stain at",
        "her side. She catches your sleeve with the other."
      ),
      paste(
        "'Efa,' she gasps. 'I count the Empire's grain for them. I have been counting it for",
        "Gwynedd, too. This ledger has everything: where their food is, how many arrows,",
        "which gates open on whose word. Take it to the war council in Caernarfon. It is the",
        "only thing that will let us strike them where it hurts.'"
      ),
      paste(
        "'Don't stop for me,' she adds. 'I have a few things to tell the guards when they",
        "come.' You take the ledger from her shaking hand."
      )
    ),
    gives    = "Imperial ledger",
    reminder = paste(
      "There is no point lingering in the camp with a stolen ledger in your pack. The war",
      "council in Caernarfon is waiting."
    ),
    finished = paste(
      "A patch of trampled earth by the wagon marks where Efa lay. Someone has left a sprig of",
      "heather on it."
    ),
    steps = list(
      list(
        kind    = "deliver", poi = "Caernarfon City", needs = "Imperial ledger",
        gives   = rep("Hiraeth bomb", LEDGER_REWARD_BOMBS),
        journal = paste(
          "Efa, a spy at Tomen y Mur, gave me the Imperial quartermaster's ledger. I must take",
          "it to the war council in Caernarfon City."
        ),
        text    = c(
          paste(
            "The war council meets at the back of a wool warehouse, a dozen tired captains",
            "around an upturned barrel. Their leader turns the ledger's pages, whistling",
            "softly. 'Where did you get this?'"
          ),
          paste(
            "'From a woman called Efa.' A long silence. 'Then she did not die for nothing.'",
            "The captain counts coins from the war chest into your hands. 'They'll never see",
            "it coming. Thank you, Aeriaid.'"
          ),
          paste(
            "He hesitates, then nods to a lieutenant, who drags a crate across the boards and",
            "lifts out sealed clay jars, one after another, each stamped with a spiral. 'Hiraeth",
            "bombs,' says the captain. 'The druids make them from grief. Throw one, and it",
            "wounds whatever it hits, however thick its armour, and strips some of the armour",
            "away for the rest of the fight. Use them on the commander.'"
          )
        )
      )
    ),
    reward = 140,
    done   = paste(
      "I took a spy's ledger from the Imperial camp at Tomen y Mur to the war council in",
      "Caernarfon, and was paid from the war chest and given a crate of Hiraeth bombs."
    )
  ),

  # ---- Caerhun: free the prisoners, then see them safe ----------------------------
  list(
    name   = "The gaol at Caerhun",
    giver  = "Caerhun",
    intro  = c(
      paste(
        "Behind the barred window of the gaol block, grimy faces press against the iron:",
        "refugees taken on the roads, a monk in a torn habit, a boy of twelve. The monk's",
        "whisper carries across the yard."
      ),
      paste(
        "'Aeriaid? God be praised. Brother Ifor. They took us for carrying messages, which is",
        "a lie, and half the others for nothing at all. The gaoler is a drunk, but he does",
        "not hold the key. Any soldier of the guard can open this door, and none of them will",
        "lend it to us. Take it from them, if you can.'"
      ),
      paste(
        "'Three of the guard will do it,' says Ifor. 'They pass the key between them. Defeat",
        "them as they patrol the camp, and bring it back and let us out. We will go to your",
        "farm, in the south. Folk like us are always welcome there.'"
      )
    ),
    reminder = paste(
      "'Three guards,' hisses Brother Ifor through the bars. 'The key. Quickly, before they",
      "change the watch.'"
    ),
    finished = paste(
      "The gaol at Caerhun stands empty, its door swinging on its hinges, and a few cold",
      "blankets on the floor."
    ),
    steps = list(
      list(
        kind    = "defeat", enemy = "^Soldier", count = 3L, gives = "Cell key",
        journal = paste(
          "Brother Ifor and the other prisoners at Caerhun need the cell key from the Imperial",
          "guard. I must defeat three soldiers."
        ),
        text    = paste(
          "The third soldier goes down, and from his belt falls a heavy iron key on a leather",
          "thong. The prisoners at Caerhun are waiting."
        )
      ),
      list(
        kind    = "deliver", poi = "Caerhun", needs = "Cell key",
        journal = "I have the cell key. I must return to Caerhun and free the prisoners.",
        text    = c(
          paste(
            "The lock grinds, and the door swings open. The prisoners stumble out blinking,",
            "the boy clutching the monk's sleeve. Brother Ifor grips your hand in both his."
          ),
          paste(
            "'To your farm, in the south,' he says. 'We will find it. God keep you, Aeriaid.'",
            "You hold open a gap in the palisade, and they slip out into the dusk, one by",
            "one."
          )
        )
      ),
      list(
        kind    = "visit", poi = "Starting farm",
        journal = paste(
          "The freed prisoners were bound for my starting farm in the south. I should check",
          "that they arrived safely."
        ),
        text    = c(
          paste(
            "In the farmyard, a dozen thin, dirty refugees sit on straw bales eating cawl, a",
            "monk among them. The farmers say they arrived at dawn, footsore, and have been",
            "telling anyone who will listen what you did."
          ),
          paste(
            "'They had a collection,' says one of the farmers shyly, handing you a purse.",
            "'It isn't much. It is everything they had.'"
          )
        )
      )
    ),
    reward = 160,
    done   = paste(
      "I freed the prisoners of Caerhun, and found them safe at the farm. They gave me what",
      "little they had."
    )
  )
)
