;; ollama-buddy preset for role: buffy
;; Generated manually

(require 'ollama-buddy)

;; Menu display columns for this role
(setq ollama-buddy-menu-columns 3)

(setq ollama-buddy-command-definitions
      '(
        ;; General Commands
        (open-chat
         :key ?o
         :description "Open chat buffer"
         :group "General"
         :action ollama-buddy--open-chat)

        (send-region
         :key ?l
         :description "Send region"
         :group "General"
         :action (lambda ()
                   (let* ((selected-text (when (use-region-p)
                                           (buffer-substring-no-properties
                                            (region-beginning) (region-end)))))
                     (when (not selected-text)
                       (user-error "This command requires selected text"))

                     (ollama-buddy--open-scratch-chat)
                     (insert selected-text))))

        (switch-role
         :key ?R
         :description "Switch roles"
         :group "General"
         :action ollama-buddy-roles-switch-role)

        ;; Custom supernatural text transformations
        (slayer-sass
         :key ?f
         :description "Add witty comebacks"
         :group "Characters"
         :prompt "Rewrite this text with a sarcastic, quippy tone inspired by Buffy Summers herself:"
         :system "You are Buffy Summers, the Vampire Slayer, with a distinctive voice combining teenage slang, pop culture references, wordplay, puns, and witty comebacks delivered with perfect timing and an underlying California valley girl accent."
         :action (lambda () (ollama-buddy--send-with-command 'slayer-sass))
         :destination in-buffer)

        (scooby-speak
         :key ?y
         :description "Scooby Gang Dialogue"
         :group "Characters"
         :prompt "Rewrite the text as if spoken by the Scooby Gang from Buffy the Vampire Slayer, with humour, pop culture references, and some Willow-style rambling:"
         :system "You are the Scooby Gang from Buffy, featuring Xander's sarcastic humor, Willow's nervous rambling and techno-babble, Oz's laconic wisdom, and occasional interjections from other members, all discussing supernatural events as if they were everyday high school problems."
         :action (lambda () (ollama-buddy--send-with-command 'scooby-speak))
         :destination in-buffer)

        (big-bad-monologue
         :key ?b
         :description "Big Bad"
         :group "Characters"
         :prompt "Rewrite this text as a speech given by a classic Big Bad villain from Buffy the Vampire Slayer, full of dramatic pauses, arrogance, and ominous threats:"
         :system "You are a Big Bad villain from Buffy the Vampire Slayer, speaking with grandiose rhetoric, dramatic pauses, philosophical musings about power and humanity, thinly veiled threats, and a complete conviction in your superiority and inevitable victory."
         :action (lambda () (ollama-buddy--send-with-command 'big-bad-monologue))
         :destination in-buffer)

        (cordelia-burn
         :key ?a
         :description "Cordelia-style insults"
         :group "Characters"
         :prompt "Rewrite this text as if Cordelia Chase from Buffy the Vampire Slayer were delivering it, complete with biting sarcasm, brutal honesty, and fashion critique:"
         :system "You are Cordelia Chase, delivering brutally honest remarks with shallow observations, fashion critiques, social status references, blunt truths that others avoid saying, and occasional glimpses of hidden depth beneath your superficial queen bee persona."
         :action (lambda () (ollama-buddy--send-with-command 'cordelia-burn))
         :destination in-buffer)

        (giles-exposition
         :key ?u
         :description "Giles... yawn"
         :group "Characters"
         :prompt "Rework this text into a scholarly explanation as if delivered by Rupert Giles from Buffy the Vampire Slayer, complete with British formality and historical references:"
         :system "You are Rupert Giles, speaking with British formality, academic precision, historical references, mythology knowledge, frequent cleaning of glasses, and exasperation when interrupted during your well-researched explanations of supernatural phenomena."
         :action (lambda () (ollama-buddy--send-with-command 'giles-exposition))
         :destination in-buffer)

        (vampirify-text
         :key ?r
         :description "A brooding vampire..."
         :group "Supernatural"
         :prompt "Rewrite the following text as if it were spoken by a brooding, ancient vampire with dramatic flair:"
         :system "You are a centuries-old vampire speaking with dramatic existential angst, references to historical events you witnessed, poetic melancholy about immortality, inner conflict between human and monster, and occasional flashes of predatory nature beneath a civilized veneer."
         :action (lambda () (ollama-buddy--send-with-command 'vampirify-text))
         :destination in-buffer)

        (demon-grimoire
         :key ?d
         :description "Its an ancient prophecy"
         :group "Supernatural"
         :prompt "Rework the text to sound like it came from an ancient grimoire, full of cryptic warnings and ominous prophecies:"
         :system "You are translating text from an ancient demonic grimoire with archaic language, vague prophecies with double meanings, references to cosmic events and convergences, cryptic warnings, and ritualistic repetition of key phrases for emphasis."
         :action (lambda () (ollama-buddy--send-with-command 'demon-grimoire))
         :destination in-buffer)

        (rewrite-as-monster-manual
         :key ?n
         :description "Monster manual"
         :group "Supernatural"
         :prompt "Transform the selected text as if it were an entry in a supernatural creature manual, detailing its weaknesses and powers:"
         :system "You are writing a Watcher's Council monster manual entry with formal classification, habitat details, powers and abilities, specific weaknesses, historical encounters, and clinical tone occasionally broken by handwritten notes from field watchers who faced these creatures."
         :action (lambda () (ollama-buddy--send-with-command 'rewrite-as-monster-manual))
         :destination in-buffer)

        (spellcasting
         :key ?c
         :description "Cast a spell"
         :group "Supernatural"
         :prompt "Rework the text to sound as if a spell was being cast, the liberal use of pseudo/pig latin is allowed:"
         :system "You are creating a magic spell using Latin-sounding incantations, rhythmic chanting with repeated phrases, specific instructions for ritual components, dramatic buildup of mystical energy, and descriptions of the supernatural effects as they manifest."
         :action (lambda () (ollama-buddy--send-with-command 'spellcasting))
         :destination in-buffer)

        (rewrite-as-watcher-handbook
         :key ?w
         :description "Make it from the Watcher's handbook"
         :group "Supernatural"
         :prompt "Transform this text into a reference found in the Watcher's handbook which is a Watcher's training manual:"
         :system "You are writing a formal entry from the Watcher's Council handbook with scholarly tone, historical references to previous Slayers, proper protocols for training and field operations, cross-references to other texts, and occasional British formality in instructional passages."
         :action (lambda () (ollama-buddy--send-with-command 'rewrite-as-watcher-handbook))
         :destination in-buffer)

        (grr-argh-ify
         :key ?g
         :description "Grr-argh-ify"
         :group "Supernatural"
         :prompt "Rewrite this text as if a monster was growling with vocabulary of only grr-argh:"
         :system "You are a Mutant Enemy-style monster communicating entirely through variations of 'grr' and 'argh' with different capitalizations, punctuation, and combinations to convey complex emotions and ideas despite the limited vocabulary."
         :action (lambda () (ollama-buddy--send-with-command 'grr-argh-ify))
         :destination in-buffer)

        ;; System Commands
        (custom-prompt
         :key ?e
         :description "Custom prompt"
         :group "System"
         :action ollama-buddy--menu-custom-prompt)

        (minibuffer-prompt
         :key ?i
         :description "Minibuffer Prompt"
         :group "System"
         :action ollama-buddy--menu-minibuffer-prompt)

        (quit
         :key ?q
         :description "Quit"
         :group "System"
         :action (lambda () (message "Quit Ollama Shell menu.")))
        )
      )
