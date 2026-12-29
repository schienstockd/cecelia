<!-- The one answer to a track flag: "Fine" takes it off the list, "Flag again" puts it back. In the timeline's rows and
     the viewer's Tracks strip. -->
<script setup lang="ts">
defineProps<{ fine?: boolean; disabled?: boolean }>()
defineEmits<{ answer: [] }>()
</script>

<template>
  <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="disabled"
          v-tooltip.left="fine ? 'Put it back on the list' : 'Nothing to fix here: take it off the list'"
          @click="$emit('answer')">{{ fine ? 'Flag again' : 'Fine' }}</button>
</template>
