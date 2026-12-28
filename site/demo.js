// A model of the conflict rules in PROTOCOL.org. Each version counts the edits
// made on each device, which shows whether one version follows another.
(() => {
  const names = ['Desktop', 'Laptop'], list = 'Packing list.txt';
  const root = document.querySelector('.devices'), said = document.querySelector('#said');
  const button = document.querySelector('#connection');
  let devices, connected, timer;

  const say = text => { said.textContent = text; };
  const follows = (a, b) => a.edits.every((n, i) => n >= b.edits[i]);
  const copy = file => ({text: file.text, edits: [...file.edits]});

  function sync() {
    let conflict = false;
    for (const name of new Set(devices.flatMap(files => [...files.keys()]))) {
      const [a, b] = devices.map(files => files.get(name));
      if (!a || !b) { devices[a ? 1 : 0].set(name, copy(a || b)); continue; }
      if (follows(a, b)) { devices[1].set(name, copy(a)); continue; }
      if (follows(b, a)) { devices[0].set(name, copy(b)); continue; }
      const edits = a.edits.map((n, i) => Math.max(n, b.edits[i]));
      const same = a.text === b.text;
      // The desktop's version keeps the name. Any rule works if every device uses the same one.
      for (const files of devices) files.set(name, {text: a.text, edits: [...edits]});
      if (same) continue;
      conflict = true;
      const stem = name.replace(/\.txt$/, '');
      let other = `${stem} (from Laptop).txt`;
      for (let n = 2; devices[0].has(other); n++) other = `${stem} (from Laptop ${n}).txt`;
      for (const files of devices) files.set(other, {text: b.text, edits: [0, 1]});
    }
    say(conflict ? 'You changed the list on both, so both versions were kept.' : 'Both devices have the same files.');
    draw();
  }

  function draw() {
    document.querySelectorAll('.device').forEach((box, d) => {
      const holder = box.querySelector('.files'), files = devices[d];
      for (const old of [...holder.children]) if (!files.has(old.dataset.name)) old.remove();
      for (const [name, file] of files) {
        let card = [...holder.children].find(c => c.dataset.name === name);
        if (!card) {
          card = document.createElement('div');
          card.className = name === list ? 'file' : 'file copy';
          card.dataset.name = name;
          const label = document.createElement('label'), area = document.createElement('textarea');
          area.id = `file-${d}-${holder.children.length}-${Date.now()}`;
          area.maxLength = 400; area.spellcheck = false;
          label.htmlFor = area.id; label.textContent = name;
          area.addEventListener('input', () => edit(d, name, area.value));
          card.append(label, area); holder.append(card);
        }
        const area = card.querySelector('textarea');
        if (area.value !== file.text) area.value = file.text;
      }
    });
    root.classList.toggle('off', !connected);
    button.textContent = connected ? 'Connected' : 'Disconnected';
    button.setAttribute('aria-pressed', connected);
  }

  function edit(d, name, text) {
    const file = devices[d].get(name);
    file.text = text; file.edits[d]++;
    clearTimeout(timer);
    if (connected) timer = setTimeout(sync, 350);
    else say(`Changed on the ${names[d].toLowerCase()} only. They're disconnected.`);
  }

  function reset() {
    clearTimeout(timer);
    connected = true;
    devices = names.map(() => new Map([[list, {text: 'Passport\nCharger\nRain jacket', edits: [1, 0]}]]));
    document.querySelectorAll('.files').forEach(f => f.replaceChildren());
    draw(); say('Both devices have the same file.');
  }

  button.addEventListener('click', () => {
    clearTimeout(timer);
    if (connected) sync();
    connected = !connected;
    if (connected) sync();
    else { draw(); say('Disconnected. Change the list on both devices.'); }
  });
  document.querySelector('#reset').addEventListener('click', reset);
  reset();
})();
